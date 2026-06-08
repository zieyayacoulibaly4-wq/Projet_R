# ============================================================
#  PARTIE 3 — Fonctions prédéfinies  (Q11 à Q15)
#  Projet RStudio — L2 Big Data 2026
# ============================================================

# install.packages(c("dplyr","tidyr","purrr"))

library(dplyr)
library(tidyr)
library(purrr)

if (!exists("ventes")) {
  ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE)
  ventes$date      <- as.Date(ventes$date)
  ventes$categorie <- as.factor(ventes$categorie)
  ventes$region    <- as.factor(ventes$region)
  ventes$promotion <- as.factor(ventes$promotion)
  ventes$ca        <- ventes$prix_unitaire * ventes$quantite
}

# ──────────────────────────────────────────────────────────────
# Q11 — Tableau résumé région × catégorie (dplyr)
# ──────────────────────────────────────────────────────────────
tableau <- ventes %>%
  group_by(region, categorie) %>%
  summarise(
    ca_total       = round(sum(ca), 2),
    prix_moy       = round(mean(prix_unitaire), 2),
    n_transactions = n(),
    .groups        = "drop"
  ) %>%
  arrange(desc(ca_total))

cat("=== Q11 — Résumé région × catégorie ===\n"); print(tableau, n = Inf)

# ──────────────────────────────────────────────────────────────
# Q12 — pivot_wider / pivot_longer
# ──────────────────────────────────────────────────────────────
# Format large : une colonne par catégorie
large <- tableau %>%
  select(region, categorie, ca_total) %>%
  pivot_wider(names_from = categorie, values_from = ca_total,
              names_prefix = "CA_")

cat("\n=== Q12 — Format LARGE ===\n"); print(large)

# Retour en format long
long <- large %>%
  pivot_longer(cols = starts_with("CA_"), names_to = "categorie",
               names_prefix = "CA_", values_to = "ca_total")

cat("\n=== Q12 — Format LONG ===\n"); print(long, n = Inf)
cat("\nFormat large  → lecture humaine, tableaux croisés, Excel\n")
cat("Format long   → ggplot2, modèles statistiques, dplyr (tidy data)\n")

# ──────────────────────────────────────────────────────────────
# Q13 — map purrr : stats prix par produit
# ──────────────────────────────────────────────────────────────
par_produit <- split(ventes$prix_unitaire, ventes$produit)

stats_produit <- map(par_produit, ~ list(
  moyenne    = round(mean(.x), 2),
  ecart_type = round(sd(.x), 2),
  n          = length(.x)
))

cat("\n=== Q13 — Stats prix par produit (map) ===\n"); print(stats_produit)

# Version tableau lisible
stats_df <- map_dfr(par_produit,
  ~ tibble(moyenne = round(mean(.x), 2), ecart_type = round(sd(.x), 2), n = length(.x)),
  .id = "produit")

cat("\nVersion data frame :\n"); print(stats_df)

# ──────────────────────────────────────────────────────────────
# Q14 — Clients ayant acheté dans toutes les régions
# ──────────────────────────────────────────────────────────────
nb_regions <- n_distinct(ventes$region)

clients_partout <- ventes %>%
  group_by(client_id) %>%
  summarise(n_regions = n_distinct(region), .groups = "drop") %>%
  filter(n_regions == nb_regions) %>%
  arrange(client_id)

cat(sprintf("\n=== Q14 — Clients présents dans les %d régions : %d clients ===\n",
            nb_regions, nrow(clients_partout)))
print(clients_partout)

# ──────────────────────────────────────────────────────────────
# Q15 — case_when : variable performance
# ──────────────────────────────────────────────────────────────
ventes <- ventes %>%
  mutate(performance = case_when(
    ca < 100             ~ "Faible",
    ca >= 100 & ca <= 500 ~ "Moyen",
    ca > 500             ~ "Eleve"
  ))

cat("\n=== Q15 — Répartition performance par région ===\n")

rep_perf <- ventes %>%
  group_by(region, performance) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(region) %>%
  mutate(pct = round(n / sum(n) * 100, 1)) %>%
  arrange(region, performance)

print(rep_perf, n = Inf)

