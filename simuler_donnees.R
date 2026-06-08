# ============================================================
#  simuler_donnees.R
#  Projet RStudio — L2 Big Data 2026
#  Génère le fichier ventes.csv (3 000 transactions sur 2 ans)
#  Auteur COULIBALY Zié Yaya
# ============================================================

set.seed(42)

# ── Paramètres généraux ──────────────────────────────────────
n_transactions <- 3000
n_clients      <- 200
date_debut     <- as.Date("2024-01-01")
date_fin       <- as.Date("2025-12-31")

# ── Référentiel produits ─────────────────────────────────────
produits_par_cat <- list(
  A = c("Laptop", "Tablette", "Ecran"),
  B = c("Chaise", "Bureau", "Lampe"),
  C = c("Stylo", "Cahier", "Agenda")
)

prix_base <- c(
  Laptop = 899, Tablette = 349, "Ecran" = 249,
  Chaise = 189, Bureau   = 320, Lampe   =  59,
  Stylo  =   4, Cahier   =   8, Agenda  =  12
)

# ── Saisonnalité (coefficient mensuel) ───────────────────────
saisonnalite <- c(
  `1` = 0.70, `2` = 0.75, `3` = 0.90, `4` = 1.00,
  `5` = 1.05, `6` = 1.10, `7` = 0.80, `8` = 0.75,
  `9` = 1.00, `10`= 1.15, `11`= 1.30, `12`= 1.50
)

regions       <- c("Nord", "Sud", "Est", "Ouest")
poids_region  <- c(0.30, 0.25, 0.20, 0.25)
client_ids    <- paste0("CLI", formatC(1:n_clients, width = 4, flag = "0"))

# ── Génération des transactions ──────────────────────────────
dates     <- sample(seq(date_debut, date_fin, by = "day"),
                    n_transactions, replace = TRUE)
mois      <- as.integer(format(dates, "%m"))
categories <- sample(c("A","B","C"), n_transactions,
                     replace = TRUE, prob = c(0.40, 0.35, 0.25))

# Produit dans sa catégorie
produits <- mapply(function(cat) {
  sample(produits_par_cat[[cat]], 1)
}, categories)

# Prix unitaire avec variation ±10 % + saisonnalité
base_vec  <- prix_base[produits]
coeff_vec <- saisonnalite[as.character(mois)]
variation <- runif(n_transactions, 0.90, 1.10)
prix_unitaire <- round(base_vec * coeff_vec * variation, 2)

# Quantité (inversement corrélée au prix de base)
quantite <- mapply(function(base) {
  if (base > 200) {
    sample(1:3, 1, prob = c(0.70, 0.20, 0.10))
  } else if (base > 50) {
    sample(1:5, 1, prob = c(0.40, 0.30, 0.15, 0.10, 0.05))
  } else {
    sample(1:20, 1, prob = c(0.30, rep(0.037, 19)))
  }
}, base_vec)

# Promotion (plus fréquente en juillet, août, novembre, décembre)
promo_prob <- ifelse(mois %in% c(7, 8, 11, 12), 0.35, 0.15)
promotion  <- ifelse(runif(n_transactions) < promo_prob, "Oui", "Non")

# Réduction prix si promotion (-10 à -20 %)
prix_unitaire <- ifelse(
  promotion == "Oui",
  round(prix_unitaire * runif(n_transactions, 0.80, 0.90), 2),
  prix_unitaire
)

region    <- sample(regions, n_transactions, replace = TRUE, prob = poids_region)
client_id <- sample(client_ids, n_transactions, replace = TRUE)

# ── Assemblage du data frame ─────────────────────────────────
ventes <- data.frame(
  date          = format(dates, "%Y-%m-%d"),
  produit       = produits,
  categorie     = categories,
  prix_unitaire = prix_unitaire,
  quantite      = quantite,
  region        = region,
  client_id     = client_id,
  promotion     = promotion,
  stringsAsFactors = FALSE
)

# Tri chronologique
ventes <- ventes[order(ventes$date), ]
rownames(ventes) <- NULL

# ── Export ───────────────────────────────────────────────────
# On écrit d'abord le BOM UTF-8 manuellement (pour compatibilité Excel),
# puis on ajoute le contenu CSV en mode append.
con <- file("ventes.csv", open = "wb")
writeBin(chartr("", "", "\xef\xbb\xbf"), con)   # BOM UTF-8
close(con)
write.table(ventes, "ventes.csv", sep = ",", row.names = FALSE,
            col.names = TRUE, fileEncoding = "UTF-8", append = TRUE,
            quote = TRUE)

# ── Résumé de vérification ───────────────────────────────────
cat("✅ Fichier ventes.csv généré\n")
cat(sprintf("   Transactions : %d\n",   nrow(ventes)))
cat(sprintf("   Période      : %s → %s\n", min(ventes$date), max(ventes$date)))
cat(sprintf("   CA total     : %.2f €\n",
            sum(ventes$prix_unitaire * ventes$quantite)))
cat("\nRépartition catégories :\n"); print(table(ventes$categorie))
cat("\nRépartition régions :\n");    print(table(ventes$region))
cat("\nRépartition promotions :\n"); print(table(ventes$promotion))
