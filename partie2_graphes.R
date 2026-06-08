# ============================================================
#  PARTIE 2 — Graphes optimisés  (Q6 à Q10)
#  Projet RStudio — L2 Big Data 2026
# ============================================================

# install.packages(c("dplyr","ggplot2","plotly","viridis","ggcorrplot"))

library(dplyr)
library(ggplot2)
library(plotly)
library(viridis)
library(ggcorrplot)

# Chargement (si pas déjà fait)
if (!exists("ventes")) {
  ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE)
  ventes$date      <- as.Date(ventes$date)
  ventes$categorie <- as.factor(ventes$categorie)
  ventes$region    <- as.factor(ventes$region)
  ventes$promotion <- as.factor(ventes$promotion)
  ventes$ca        <- ventes$prix_unitaire * ventes$quantite
  ventes$mois      <- as.integer(format(ventes$date, "%m"))
  ventes$annee_mois <- format(ventes$date, "%Y-%m")
} else {
  # Si ventes existe déjà, s'assurer que les colonnes calculées sont présentes
  if (!"ca"         %in% names(ventes)) ventes$ca        <- ventes$prix_unitaire * ventes$quantite
  if (!"mois"       %in% names(ventes)) ventes$mois      <- as.integer(format(ventes$date, "%m"))
  if (!"annee_mois" %in% names(ventes)) ventes$annee_mois <- format(ventes$date, "%Y-%m")
}

mois_labels <- c("Jan","Fév","Mar","Avr","Mai","Jun",
                 "Jul","Aoû","Sep","Oct","Nov","Déc")

# ──────────────────────────────────────────────────────────────
# Q6 — Barres empilées CA mensuel par catégorie (viridis)
# ──────────────────────────────────────────────────────────────
ca_mois_cat <- ventes %>%
  group_by(annee_mois, categorie) %>%
  summarise(ca = sum(ca), .groups = "drop")

p6 <- ggplot(ca_mois_cat, aes(x = annee_mois, y = ca, fill = categorie)) +
  geom_bar(stat = "identity") +
  scale_fill_viridis_d(name = "Catégorie") +
  scale_y_continuous(labels = scales::comma_format(suffix = " €")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 7)) +
  labs(title = "Q6 — CA mensuel par catégorie", x = "Mois", y = "CA (€)")

print(p6)
ggsave("Q6_barres_empilees.png", p6, width = 14, height = 5, dpi = 150)

# ──────────────────────────────────────────────────────────────
# Q7 — Boxplot interactif prix unitaire (plotly)
# ──────────────────────────────────────────────────────────────
p7_base <- ggplot(ventes,
                  aes(x = categorie, y = prix_unitaire,
                      fill = promotion,
                      text = paste0("Produit: ", produit,
                                    "\nPrix: ", prix_unitaire, " €",
                                    "\nRégion: ", region))) +
  geom_boxplot(outlier.shape = 21, alpha = 0.8) +
  facet_wrap(~ region, ncol = 2) +
  scale_fill_manual(values = c("Non" = "#4575b4", "Oui" = "#d73027")) +
  theme_minimal() +
  labs(title = "Q7 — Prix unitaire par catégorie et région",
       x = "Catégorie", y = "Prix (€)")

ggplotly(p7_base, tooltip = "text")

# ──────────────────────────────────────────────────────────────
# Q8 — Scatter CA × quantité + loess + ggplotly
# ──────────────────────────────────────────────────────────────
p8_base <- ggplot(ventes, aes(x = quantite, y = ca, color = categorie)) +
  geom_point(alpha = 0.35, size = 1) +
  geom_smooth(method = "loess", se = TRUE, color = "black",
              linewidth = 0.8, linetype = "dashed") +
  facet_wrap(~ region, ncol = 2) +
  scale_color_viridis_d() +
  theme_minimal() +
  labs(title = "Q8 — CA vs Quantité par région (loess)",
       x = "Quantité", y = "CA (€)")

ggplotly(p8_base)
ggsave("Q8_scatter_loess.png", p8_base, width = 12, height = 7, dpi = 150)

# ──────────────────────────────────────────────────────────────
# Q9 — Corrélogramme
# ──────────────────────────────────────────────────────────────
mat_cor <- cor(ventes[, c("prix_unitaire","quantite","ca","mois")],
               use = "complete.obs")

p9 <- ggcorrplot(mat_cor, method = "circle", type = "lower",
                 lab = TRUE, lab_size = 4,
                 colors = c("#d73027", "white", "#4575b4"),
                 title = "Q9 — Corrélogramme des variables quantitatives",
                 ggtheme = theme_minimal())
print(p9)
ggsave("Q9_correlogramme.png", p9, width = 6, height = 5, dpi = 150)

cat("\nInterprétation Q9 :\n")
cat("  CA ↔ prix_unitaire : forte corrélation positive\n")
cat("  CA ↔ quantite      : corrélation positive modérée\n")
cat("  prix_unitaire ↔ quantite : légèrement négative\n")

# ──────────────────────────────────────────────────────────────
# Q10 — Heatmap CA moyen par jour × mois
# ──────────────────────────────────────────────────────────────
jours_ordre <- c("lundi","mardi","mercredi","jeudi","vendredi","samedi","dimanche")

ventes$jour <- factor(tolower(weekdays(ventes$date)), levels = rev(jours_ordre))
ventes$mois_label <- factor(mois_labels[ventes$mois], levels = mois_labels)

heat <- ventes %>%
  group_by(jour, mois_label) %>%
  summarise(ca_moy = mean(ca), .groups = "drop") %>%
  filter(!is.na(jour))

p10 <- ggplot(heat, aes(x = mois_label, y = jour, fill = ca_moy)) +
  geom_tile(color = "white", linewidth = 0.4) +
  geom_text(aes(label = round(ca_moy, 0)), size = 3,
            color = "white", fontface = "bold") +
  scale_fill_viridis_c(option = "C", name = "CA moyen (€)") +
  theme_minimal() +
  labs(title = "Q10 — Heatmap CA moyen par jour et mois",
       x = "Mois", y = "Jour")

print(p10)
ggsave("Q10_heatmap.png", p10, width = 12, height = 4, dpi = 150)

