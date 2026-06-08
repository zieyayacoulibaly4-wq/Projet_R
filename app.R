# ============================================================
#  APPLICATION SHINY — Analyse des ventes  (Q26–Q31)
#  Projet RStudio — L2 Big Data 2026
#
#  Packages : install.packages(c("shiny","dplyr","ggplot2","plotly","DT","zoo","cluster"))
# ============================================================

library(shiny)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(zoo)
library(cluster)
library(readr)
# ── Chargement ou génération des données ─────────────────────
ventes <- read_csv2("ventes.csv")
names(ventes)

# Génération d'un jeu de données simulé (3001 lignes)
  set.seed(42)
  n <- 3001
  ventes <- data.frame(
    date          = sample(seq(as.Date("2024-01-01"), as.Date("2025-12-31"), by="day"), n, replace=TRUE),
    client_id     = sample(paste0("C", sprintf("%04d", 1:300)), n, replace=TRUE),
    produit       = sample(c("Laptop","Téléphone","Tablette","Écran","Clavier","Souris","Casque","Imprimante"), n, replace=TRUE),
    categorie     = sample(c("Électronique","Accessoires","Bureautique"), n, replace=TRUE, prob=c(0.4,0.4,0.2)),
    region        = sample(c("Nord","Sud","Est","Ouest"), n, replace=TRUE),
    prix_unitaire = round(runif(n, 10, 1500), 2),
    quantite      = sample(1:10, n, replace=TRUE),
    promotion     = sample(c("Oui","Non"), n, replace=TRUE, prob=c(0.3,0.7))
  )


# ── Nettoyage et enrichissement ───────────────────────────────
ventes$date       <- as.Date(ventes$date)
ventes$categorie  <- as.factor(ventes$categorie)
ventes$region     <- as.factor(ventes$region)
ventes$promotion  <- as.factor(ventes$promotion)
ventes$ca         <- ventes$prix_unitaire * ventes$quantite
ventes$mois       <- as.integer(format(ventes$date, "%m"))
ventes$annee_mois <- format(ventes$date, "%Y-%m")

# ── CAH pré-calculée ─────────────────────────────────────────
clients <- ventes %>%
  group_by(client_id) %>%
  summarise(
    ca_total  = sum(ca),
    n_achats  = n(),
    diversite = n_distinct(categorie),
    .groups   = "drop"
  )
mat <- scale(clients[, -1])
rownames(mat) <- clients$client_id
cah <- hclust(dist(mat), method = "ward.D2")
clients$cluster <- paste0("Cluster ", cutree(cah, k = 4))
ventes <- left_join(ventes, clients[, c("client_id", "cluster")], by = "client_id")

# ── Palettes de couleurs ──────────────────────────────────────
COULEURS <- c("#4575b4", "#d73027", "#1a9641", "#fdae61",
              "#7b2d8b", "#e08f00", "#2c7bb6", "#abd9e9")

# ── Style CSS ────────────────────────────────────────────────
kpi_css <- "
  body { background-color: #f4f6f9; }
  .kpi-box {
    background: #ffffff;
    border-left: 5px solid #4575b4;
    border-radius: 8px;
    padding: 15px 20px;
    margin: 8px 4px;
    text-align: center;
    box-shadow: 0 2px 6px rgba(0,0,0,0.08);
  }
  .kpi-val  { font-size: 26px; font-weight: bold; color: #4575b4; }
  .kpi-lab  { font-size: 12px; color: #888; margin-top: 5px; text-transform: uppercase; letter-spacing: 0.5px; }
  .kpi-box.vert   { border-color: #1a9641; }
  .kpi-box.vert   .kpi-val { color: #1a9641; }
  .kpi-box.orange { border-color: #e08f00; }
  .kpi-box.orange .kpi-val { color: #e08f00; }
  .kpi-box.violet { border-color: #7b2d8b; }
  .kpi-box.violet .kpi-val { color: #7b2d8b; }
  .well { background: #ffffff; border: none; box-shadow: 0 2px 6px rgba(0,0,0,0.06); }
"

kpi_box <- function(id, label, couleur = "") {
  div(class = paste("kpi-box", couleur),
      uiOutput(id),
      div(label, class = "kpi-lab"))
}

# ════════════════════════════════════════════════════════════
#  UI
# ════════════════════════════════════════════════════════════
ui <- fluidPage(
  tags$head(tags$style(HTML(kpi_css))),
  titlePanel("📊 Analyse des ventes 2024–2025"),

  sidebarLayout(
    sidebarPanel(width = 3,
      h4("🔍 Filtres"),
      dateRangeInput("dates", "Période :",
        start  = min(ventes$date),
        end    = max(ventes$date),
        min    = min(ventes$date),
        max    = max(ventes$date),
        format = "dd/mm/yyyy",
        language = "fr"
      ),
      checkboxGroupInput("regions", "Régions :",
        choices  = levels(ventes$region),
        selected = levels(ventes$region)
      ),
      checkboxGroupInput("categories", "Catégories :",
        choices  = levels(ventes$categorie),
        selected = levels(ventes$categorie)
      ),
      selectInput("promo", "Promotion :",
        choices  = c("Toutes", "Oui", "Non"),
        selected = "Toutes"
      ),
      actionButton("reset", "↺ Réinitialiser", class = "btn-warning btn-sm"),
      hr(),
      downloadButton("dl_csv", "⬇ Télécharger CSV"),
      br(), br(),
      downloadButton("dl_pdf", "📄 Rapport PDF")
    ),

    mainPanel(width = 9,
      tabsetPanel(

        # ── Onglet 1 : Vue d'ensemble ────────────────────────
        tabPanel("📋 Vue d'ensemble",
          br(),
          fluidRow(
            column(3, kpi_box("kpi_ca",     "CA total",        "")),
            column(3, kpi_box("kpi_tx",     "Transactions",    "vert")),
            column(3, kpi_box("kpi_panier", "Panier moyen",    "orange")),
            column(3, kpi_box("kpi_cli",    "Clients uniques", "violet"))
          ),
          br(),
          fluidRow(
            column(6, plotlyOutput("g_cat",    height = 300)),
            column(6, plotlyOutput("g_region", height = 300))
          )
        ),

        # ── Onglet 2 : Analyse temporelle ───────────────────
        tabPanel("📈 Analyse temporelle",
          br(),
          fluidRow(
            column(5, sliderInput("fenetre", "Moyenne mobile (jours) :",
                                  min = 1, max = 30, value = 7, step = 1)),
            column(4, br(), checkboxInput("show_mm", "Afficher moyenne mobile", TRUE))
          ),
          plotlyOutput("g_temporal", height = 360),
          br(),
          plotlyOutput("g_mensuel",  height = 300)
        ),

        # ── Onglet 3 : Géographie ───────────────────────────
        tabPanel("🗺 Géographie",
          br(),
          plotlyOutput("g_geo", height = 340),
          br(),
          DTOutput("t_region")
        ),

        # ── Onglet 4 : Segments clients ─────────────────────
        tabPanel("👥 Segments clients",
          br(),
          fluidRow(
            column(6, plotlyOutput("g_clusters", height = 340)),
            column(6, DTOutput("t_clusters"))
          ),
          br(),
          selectInput("cluster_sel", "Filtrer par cluster :",
                      choices = c("Tous", sort(unique(clients$cluster)))),
          DTOutput("t_transactions")
        )
      )
    )
  )
)

# ════════════════════════════════════════════════════════════
#  SERVER
# ════════════════════════════════════════════════════════════
server <- function(input, output, session) {

  # ── Réinitialisation des filtres ──────────────────────────
  observeEvent(input$reset, {
    updateDateRangeInput(session, "dates",
      start = min(ventes$date), end = max(ventes$date))
    updateCheckboxGroupInput(session, "regions",
      selected = levels(ventes$region))
    updateCheckboxGroupInput(session, "categories",
      selected = levels(ventes$categorie))
    updateSelectInput(session, "promo", selected = "Toutes")
  })

  # ── Données filtrées (réactive) ───────────────────────────
  df <- reactive({
    req(input$dates, input$regions, input$categories)

    d <- ventes %>%
      filter(
        date      >= input$dates[1],
        date      <= input$dates[2],
        region    %in% input$regions,
        categorie %in% input$categories
      )

    # CORRECTION : comparaison correcte avec le facteur
    if (input$promo == "Oui")  d <- d %>% filter(as.character(promotion) == "Oui")
    if (input$promo == "Non")  d <- d %>% filter(as.character(promotion) == "Non")

    d
  })

  # ── Garde-fou : message si df vide ───────────────────────
  df_check <- reactive({
    d <- df()
    validate(need(nrow(d) > 0, "⚠️ Aucune donnée pour les filtres sélectionnés."))
    d
  })

  # ── Q27 : KPI ─────────────────────────────────────────────
  output$kpi_ca <- renderUI({
    d <- df(); if (nrow(d) == 0) return(div("—", class="kpi-val"))
    div(paste0(format(round(sum(d$ca) / 1000, 1), nsmall = 1), " k€"), class = "kpi-val")
  })
  output$kpi_tx <- renderUI({
    d <- df(); if (nrow(d) == 0) return(div("—", class="kpi-val"))
    div(format(nrow(d), big.mark = " "), class = "kpi-val")
  })
  output$kpi_panier <- renderUI({
    d <- df(); if (nrow(d) == 0) return(div("—", class="kpi-val"))
    div(paste0(format(round(mean(d$ca), 2), nsmall = 2), " €"), class = "kpi-val")
  })
  output$kpi_cli <- renderUI({
    d <- df(); if (nrow(d) == 0) return(div("—", class="kpi-val"))
    div(n_distinct(d$client_id), class = "kpi-val")
  })

  # ── Graphes vue d'ensemble ────────────────────────────────
  output$g_cat <- renderPlotly({
    d <- df_check() %>%
      group_by(categorie) %>%
      summarise(ca = sum(ca), .groups = "drop") %>%
      arrange(desc(ca))
    n_cat <- nrow(d)
    plot_ly(d, x = ~categorie, y = ~ca, type = "bar",
            marker = list(color = COULEURS[seq_len(n_cat)])) %>%
      layout(title = "CA par catégorie",
             yaxis = list(title = "CA (€)"),
             xaxis = list(title = ""),
             plot_bgcolor  = "white",
             paper_bgcolor = "white")
  })

  output$g_region <- renderPlotly({
    d <- df_check() %>%
      group_by(region) %>%
      summarise(ca = sum(ca), .groups = "drop")
    plot_ly(d, labels = ~region, values = ~ca, type = "pie", hole = 0.45,
            marker = list(colors = COULEURS)) %>%
      layout(title = "CA par région",
             paper_bgcolor = "white")
  })

  # ── Q28 : Temporel ────────────────────────────────────────
  output$g_temporal <- renderPlotly({
    d <- df_check() %>%
      group_by(date) %>%
      summarise(ca = sum(ca), .groups = "drop") %>%
      arrange(date)

    p <- plot_ly(d, x = ~date, y = ~ca, type = "scatter", mode = "lines",
                 name = "CA quotidien",
                 line = list(color = "#4575b4", width = 1.5)) %>%
      layout(title    = "Évolution du CA quotidien",
             yaxis    = list(title = "CA (€)"),
             xaxis    = list(title = ""),
             hovermode = "x unified",
             plot_bgcolor  = "white",
             paper_bgcolor = "white")

    if (input$show_mm && nrow(d) >= input$fenetre) {
      d$mm <- rollmean(d$ca, k = input$fenetre, fill = NA, align = "right")
      p <- p %>% add_trace(
        x    = ~date, y = ~mm,
        name = paste0("MM ", input$fenetre, "j"),
        line = list(color = "#d73027", width = 2.5)
      )
    }
    p
  })

  output$g_mensuel <- renderPlotly({
    d <- df_check() %>%
      group_by(annee_mois, region) %>%
      summarise(ca = sum(ca), .groups = "drop") %>%
      arrange(annee_mois)

    plot_ly(d, x = ~annee_mois, y = ~ca, color = ~region,
            colors = COULEURS,
            type = "scatter", mode = "lines+markers") %>%
      layout(title  = "CA mensuel par région",
             xaxis  = list(tickangle = 45, title = ""),
             yaxis  = list(title = "CA (€)"),
             plot_bgcolor  = "white",
             paper_bgcolor = "white")
  })

  # ── Q29 : Géographie ──────────────────────────────────────
  output$g_geo <- renderPlotly({
    d <- df_check() %>%
      group_by(region) %>%
      summarise(ca = round(sum(ca), 0), .groups = "drop") %>%
      arrange(desc(ca))
    n_reg <- nrow(d)
    plot_ly(d, x = ~region, y = ~ca, type = "bar",
            text  = ~paste0(format(ca, big.mark = " "), " €"),
            textposition = "outside",
            marker = list(color = COULEURS[seq_len(n_reg)])) %>%
      layout(title = "CA total par région",
             xaxis = list(title = ""),
             yaxis = list(title = "CA (€)"),
             plot_bgcolor  = "white",
             paper_bgcolor = "white")
  })

  output$t_region <- renderDT({
    df_check() %>%
      group_by(region) %>%
      summarise(
        "CA (€)"      = round(sum(ca), 0),
        Transactions  = n(),
        "CA moyen"    = round(mean(ca), 2),
        Clients       = n_distinct(client_id),
        "% Promo"     = round(mean(as.character(promotion) == "Oui") * 100, 1),
        .groups = "drop"
      ) %>%
      datatable(options = list(pageLength = 5, dom = "tip"), rownames = FALSE)
  })

  # ── Q30 : Segments ────────────────────────────────────────
  output$g_clusters <- renderPlotly({
    d <- clients %>%
      group_by(cluster) %>%
      summarise(ca_moy = round(mean(ca_total), 0), .groups = "drop") %>%
      arrange(cluster)
    plot_ly(d, x = ~cluster, y = ~ca_moy, type = "bar",
            marker = list(color = COULEURS[seq_len(nrow(d))])) %>%
      layout(title = "CA moyen par cluster",
             xaxis = list(title = ""),
             yaxis = list(title = "CA moyen (€)"),
             plot_bgcolor  = "white",
             paper_bgcolor = "white")
  })

  output$t_clusters <- renderDT({
    clients %>%
      group_by(cluster) %>%
      summarise(
        Clients      = n(),
        "CA moy (€)" = round(mean(ca_total), 0),
        "Achats moy" = round(mean(n_achats), 1),
        Diversité    = round(mean(diversite), 2),
        .groups = "drop"
      ) %>%
      datatable(options = list(dom = "t"), rownames = FALSE)
  })

  output$t_transactions <- renderDT({
    d <- df_check()
    if (input$cluster_sel != "Tous")
      d <- d %>% filter(cluster == input$cluster_sel)
    d %>%
      select(date, client_id, produit, categorie, region,
             prix_unitaire, quantite, ca, promotion, cluster) %>%
      mutate(ca = round(ca, 2)) %>%
      datatable(options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })

  # ── Q31 : Téléchargements ─────────────────────────────────
  output$dl_csv <- downloadHandler(
    filename = function() paste0("ventes_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(df(), file, row.names = FALSE)
  )

  output$dl_pdf <- downloadHandler(
    filename = function() paste0("rapport_", Sys.Date(), ".pdf"),
    content  = function(file) {
      if (!file.exists("rapport_analyse.Rmd")) {
        writeLines("Fichier rapport_analyse.Rmd introuvable.", file)
        return()
      }
      rmarkdown::render(
        "rapport_analyse.Rmd",
        output_format = "pdf_document",
        output_file   = file,
        params        = list(region_filtre = "Toutes"),
        envir         = new.env(parent = globalenv())
      )
    }
  )
}

shinyApp(ui = ui, server = server)

