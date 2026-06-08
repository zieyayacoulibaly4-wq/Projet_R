# ============================================================
#  PARTIE 1 — Statistiques avancées  (Q1 à Q5)
#  Projet RStudio — L2 Big Data 2026
#  Auteur COULIBALY Zié Yaya
# ============================================================

# Packages nécessaires (installer si besoin)
# install.packages(c("dplyr","ggplot2","cluster","FactoMineR"))

library(dplyr)
library(ggplot2)
library(cluster)
library(FactoMineR)
library(readr)
# ──────────────────────────────────────────────────────────────
# Q1 — Import + résumé statistique
# ──────────────────────────────────────────────────────────────
ventes <- read_csv("ventes.csv",show_col_types = FALSE)
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

cat("=== Structure ===\n");        str(ventes)
cat("\n=== Résumé ===\n");         print(summary(ventes))
cat("\n=== Valeurs manquantes ===\n"); print(colSums(is.na(ventes)))
cat("\nCA total :", round(sum(ventes$ca), 2), "€\n")
cat("Nb clients :", n_distinct(ventes$client_id), "\n")

# ──────────────────────────────────────────────────────────────
# Q2 — CA mensuel par région + test de saisonnalité
# ──────────────────────────────────────────────────────────────
ventes$mois <- as.integer(format(ventes$date, "%m"))

# Test de Kruskal-Wallis (pas besoin de normalité)
kw <- kruskal.test(ca ~ as.factor(mois), data = ventes)
cat("\n=== Kruskal-Wallis (saisonnalité) ===\n"); print(kw)
if (kw$p.value < 0.05) cat("→ Saisonnalité significative (p < 0.05)\n")

# Graphe CA mensuel
ca_mois <- ventes %>%
  group_by(mois, region) %>%
  summarise(ca = sum(ca), .groups = "drop")

ggplot(ca_mois, aes(x = mois, y = ca, color = region, group = region)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_x_continuous(breaks = 1:12) +
  theme_minimal() +
  labs(title = "Q2 — CA mensuel par région", x = "Mois", y = "CA (€)")

# ──────────────────────────────────────────────────────────────
# Q3 — Régression linéaire multiple
# ──────────────────────────────────────────────────────────────
modele <- lm(ca ~ categorie + region + promotion, data = ventes)
cat("\n=== Régression linéaire ===\n"); print(summary(modele))
cat(sprintf("R² = %.4f  →  le modèle explique %.1f%% de la variance\n",
            summary(modele)$r.squared,
            summary(modele)$r.squared * 100))

# Graphe résidus
par(mfrow = c(2, 2)); plot(modele, main = "Q3 — Diagnostics"); par(mfrow = c(1, 1))

# ──────────────────────────────────────────────────────────────
# Q4 — CAH : segmentation clients en 4 groupes
# ──────────────────────────────────────────────────────────────
clients <- ventes %>%
  group_by(client_id) %>%
  summarise(
    ca_total      = sum(ca),
    n_achats      = n(),
    diversite_cat = n_distinct(categorie),
    .groups       = "drop"
  )

mat <- scale(clients[, c("ca_total","n_achats","diversite_cat")])
rownames(mat) <- clients$client_id

cah <- hclust(dist(mat), method = "ward.D2")

plot(cah, labels = FALSE, main = "Q4 — Dendrogramme CAH clients")
rect.hclust(cah, k = 4, border = c("blue","red","green","orange"))

clients$cluster <- paste0("G", cutree(cah, k = 4))

profils <- clients %>%
  group_by(cluster) %>%
  summarise(
    n          = n(),
    ca_moyen   = round(mean(ca_total), 0),
    achats_moy = round(mean(n_achats), 1),
    div_moy    = round(mean(diversite_cat), 2),
    .groups    = "drop"
  )
cat("\n=== Profils des clusters ===\n"); print(profils)

# ──────────────────────────────────────────────────────────────
# Q5 — ACP par région
# ──────────────────────────────────────────────────────────────
region_agg <- ventes %>%
  group_by(region) %>%
  summarise(
    ca_total   = sum(ca),
    ca_moyen   = mean(ca),
    prix_moyen = mean(prix_unitaire),
    qte_moy    = mean(quantite),
    n_clients  = n_distinct(client_id),
    .groups    = "drop"
  )

mat_acp <- as.data.frame(region_agg[, -1])
rownames(mat_acp) <- region_agg$region

acp <- prcomp(mat_acp, scale. = TRUE)
cat("\n=== ACP — variance expliquée ===\n"); print(summary(acp))
biplot(acp, main = "Q5 — ACP par région", cex = 0.8)



