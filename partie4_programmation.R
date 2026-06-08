# ============================================================
#  PARTIE 4 — Programmation R  (Q16 à Q20)
#  Projet RStudio — L2 Big Data 2026
# ============================================================

library(dplyr)
library(ggplot2)

if (!exists("ventes")) {
  ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE)
  ventes$date      <- as.Date(ventes$date)
  ventes$categorie <- as.factor(ventes$categorie)
  ventes$region    <- as.factor(ventes$region)
  ventes$promotion <- as.factor(ventes$promotion)
  ventes$ca        <- ventes$prix_unitaire * ventes$quantite
}

# ──────────────────────────────────────────────────────────────
# Q16 — Fonction resume_region()
# ──────────────────────────────────────────────────────────────
resume_region <- function(data, reg) {
  if (!reg %in% unique(data$region))
    stop(paste("Région inconnue :", reg))

  d <- data %>% filter(region == reg)

  list(
    region     = reg,
    ca_total   = round(sum(d$ca), 2),
    produit_top = d %>% count(produit) %>% slice_max(n, n=1) %>% pull(produit),
    n_clients  = n_distinct(d$client_id)
  )
}

# Test sur toutes les régions
resultats <- list()
for (reg in unique(as.character(ventes$region))) {
  resultats[[reg]] <- resume_region(ventes, reg)
  cat(sprintf("%-6s → CA: %8.0f€ | Top: %-10s | Clients: %d\n",
              reg,
              resultats[[reg]]$ca_total,
              resultats[[reg]]$produit_top,
              resultats[[reg]]$n_clients))
}

# ──────────────────────────────────────────────────────────────
# Q17 — Fonction test_normalite()
# ──────────────────────────────────────────────────────────────
test_normalite <- function(x, nom = "variable") {
  x_test <- if (length(x) > 5000) sample(x, 5000) else x
  test   <- shapiro.test(x_test)

  cat(sprintf("\n--- Shapiro-Wilk : %s ---\n", nom))
  cat(sprintf("W = %.4f | p = %.6f\n", test$statistic, test$p.value))

  if (test$p.value < 0.05)
    warning(paste0("⚠ '", nom, "' n'est PAS normale (p=", round(test$p.value,4), ")"))
  else
    cat("→ Distribution normale\n")

  # Histogramme + densité
  df_plot <- data.frame(x = x)
  p <- ggplot(df_plot, aes(x = x)) +
    geom_histogram(aes(y = after_stat(density)), bins = 40,
                   fill = "#4575b4", color = "black", alpha = 0.7) +
    geom_density(color = "red", linewidth = 1.2) +
    stat_function(fun = dnorm,
                  args = list(mean = mean(x), sd = sd(x)),
                  color = "black", linewidth = 1, linetype = "dashed") +
    theme_minimal() +
    labs(title = paste0("Q17 — Distribution : ", nom),
         subtitle = sprintf("W=%.4f | p=%.4f", test$statistic, test$p.value),
         x = nom, y = "Densité")
  print(p)
  invisible(test)
}

test_normalite(ventes$prix_unitaire, "prix_unitaire")
test_normalite(ventes$ca,            "CA")

# ──────────────────────────────────────────────────────────────
# Q18 — Fonction boxplot_categorie() — export PNG
# ──────────────────────────────────────────────────────────────
boxplot_categorie <- function(nom_var, fichier = paste0("boxplot_", nom_var, ".png")) {
  regions <- unique(as.character(ventes$region))
  couleurs <- c("#4575b4","#d73027","#1a9641","#fdae61")

  png(fichier, width = 1400, height = 700, res = 120)
  par(mfrow = c(1, 4), mar = c(4, 4, 3, 1))

  for (i in seq_along(regions)) {
    d <- ventes[ventes$region == regions[i], ]
    boxplot(d[[nom_var]] ~ d$categorie,
            col   = couleurs[i], border = "grey30",
            main  = paste0("Région : ", regions[i]),
            xlab  = "Catégorie", ylab = nom_var)
  }

  par(mfrow = c(1,1))
  dev.off()
  cat("→ Sauvegardé :", fichier, "\n")
}

boxplot_categorie("prix_unitaire")
boxplot_categorie("ca")

# ──────────────────────────────────────────────────────────────
# Q19 — Simulation Monte-Carlo (IC 95%)
# ──────────────────────────────────────────────────────────────
set.seed(123)
mu   <- mean(ventes$prix_unitaire)
sig  <- sd(ventes$prix_unitaire)
mu_q <- mean(ventes$quantite)

moyennes <- replicate(1000, {
  mean(rnorm(100, mu, sig) * rpois(100, mu_q))
})

ic <- quantile(moyennes, c(0.025, 0.975))
cat(sprintf("\n=== Q19 — Monte-Carlo ===\n"))
cat(sprintf("CA moyen simulé : %.2f €\n", mean(moyennes)))
cat(sprintf("IC 95%%          : [%.2f € ; %.2f €]\n", ic[1], ic[2]))

p19 <- ggplot(data.frame(m = moyennes), aes(x = m)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50,
                 fill = "#4575b4", color = "white", alpha = 0.8) +
  geom_density(color = "#d73027", linewidth = 1.2) +
  geom_vline(xintercept = c(ic[1], ic[2]),
             color = "#d73027", linetype = "dashed", linewidth = 1) +
  theme_minimal() +
  labs(title = "Q19 — Monte-Carlo : distribution du CA moyen simulé",
       subtitle = sprintf("IC 95%% = [%.1f€ ; %.1f€]", ic[1], ic[2]),
       x = "CA moyen (€)", y = "Densité")

print(p19)
ggsave("Q19_monte_carlo.png", p19, width = 9, height = 4, dpi = 150)

# ──────────────────────────────────────────────────────────────
# Q20 — Fonction rapport_client()
# ──────────────────────────────────────────────────────────────
rapport_client <- function(id) {
  if (!id %in% ventes$client_id)
    stop(paste("Client introuvable :", id))

  d <- ventes %>% filter(client_id == id) %>% arrange(date)

  cat(strrep("-", 45), "\n")
  cat(sprintf("  CLIENT : %s\n", id))
  cat(strrep("-", 45), "\n")
  cat(sprintf("  Total dépensé   : %.2f €\n",  sum(d$ca)))
  cat(sprintf("  Panier moyen    : %.2f €\n",  mean(d$ca)))
  cat(sprintf("  Nb achats       : %d\n",       nrow(d)))
  cat(sprintf("  Produit favori  : %s\n",
              d %>% count(produit) %>% slice_max(n,n=1) %>% pull(produit)))
  cat(sprintf("  Région princip. : %s\n",
              d %>% count(region)  %>% slice_max(n,n=1) %>% pull(region)))
  cat(strrep("-", 45), "\n")

  p <- ggplot(d %>% mutate(ca_cumul = cumsum(ca)), aes(x = date)) +
    geom_col(aes(y = ca), fill = "#4575b4", alpha = 0.5, width = 3) +
    geom_line(aes(y = ca_cumul), color = "#d73027", linewidth = 1.2) +
    theme_minimal() +
    labs(title = paste0("Q20 — Historique client : ", id),
         x = "Date", y = "CA (€)",
         caption = "Barres = CA / transaction | Rouge = CA cumulé")
  print(p)
}

rapport_client("CLI0001")
rapport_client("CLI0042")

# Test erreur
tryCatch(rapport_client("CLI9999"),
         error = function(e) cat("Erreur :", conditionMessage(e), "\n"))

