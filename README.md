# 📊 Projet RStudio — Analyse de Données de Ventes
**L2 Big Data | Session 2026**

Projet complet d'analyse de données réalisé avec RStudio, couvrant les statistiques avancées, la visualisation, la programmation R, la génération de documents et une application Shiny interactive.

---

## 📁 Structure du dépôt

```
projet-rstudio/
│
├── data/
│   ├── ventes.csv                  # Jeu de données principal
│   └── simuler_donnees.R           # Script de génération des données simulées
│
├── scripts/
│   ├── 01_analyse_statistique.R    # Questions Q1–Q5 : statistiques avancées
│   ├── 02_graphes.R                # Questions Q6–Q10 : visualisations
│   ├── 03_fonctions_predefinies.R  # Questions Q11–Q15 : tidyverse & apply
│   ├── 04_programmation.R          # Questions Q16–Q20 : fonctions personnalisées
│   └── 05_utils.R                  # Fonctions utilitaires partagées
│
├── rapport/
│   ├── rapport_analyse.Rmd         # Rapport principal R Markdown
│   ├── biblio.bib                  # Bibliographie (références méthodes)
│   ├── rapport_analyse.pdf         # Rapport compilé (PDF, max 20 pages)
│   └── rapport_analyse.html        # Rapport compilé (HTML interactif)
│
├── bookdown/
│   ├── index.Rmd                   # Page d'accueil du mini-site
│   ├── 01-intro.Rmd                # Introduction & exploration
│   ├── 02-analyse.Rmd              # Modélisation statistique
│   ├── 03-visualisations.Rmd       # Graphiques
│   └── _bookdown.yml               # Configuration bookdown
│
├── shiny/
│   ├── app.R                       # Application Shiny (ui + server)
│   ├── global.R                    # Chargement des données et librairies
│   └── www/                        # Ressources statiques (CSS, images)
│
└── README.md                       # Ce fichier
```

---

## 🚀 Lancer le projet

### Prérequis

- R >= 4.2.0
- RStudio >= 2023.x
- Packages R nécessaires :

```r
install.packages(c(
  "tidyverse", "ggplot2", "plotly", "corrplot", "ggcorrplot",
  "shiny", "shinydashboard", "leaflet", "DT", "fmsb",
  "rmarkdown", "bookdown", "rmdformats", "knitr",
  "factoextra", "cluster", "FactoMineR"
))
```

### Récupérer les données

```r
# Option 1 : Téléchargement direct
download.file("http://example.com/ventes.csv", destfile = "data/ventes.csv")

# Option 2 : Génération locale
source("data/simuler_donnees.R")
```

### Exécuter les analyses

```r
# Lancer les scripts dans l'ordre
source("scripts/01_analyse_statistique.R")
source("scripts/02_graphes.R")
source("scripts/03_fonctions_predefinies.R")
source("scripts/04_programmation.R")
```

### Compiler le rapport

```r
# Rapport PDF et HTML
rmarkdown::render("rapport/rapport_analyse.Rmd", output_format = "all")

# Rapport paramétré pour la région Nord
rmarkdown::render("rapport/rapport_analyse.Rmd",
                  params = list(region = "Nord"),
                  output_file = "rapport_Nord.pdf")

# Mini-site bookdown
bookdown::render_book("bookdown/")
```

### Lancer l'application Shiny

```r
shiny::runApp("shiny/")
```

---

## 📋 Contenu du projet

| Partie | Thème | Questions |
|--------|-------|-----------|
| 1 | Analyse statistique & modélisation | Q1 – Q5 |
| 2 | Graphes optimisés (ggplot2, plotly) | Q6 – Q10 |
| 3 | Fonctions prédéfinies (tidyverse) | Q11 – Q15 |
| 4 | Programmation R | Q16 – Q20 |
| 5 | Production de documents (R Markdown, bookdown) | Q21 – Q25 |
| 6 | Application Shiny interactive | Q26 – Q31 |

---

## 🌐 Application Shiny

L'application est déployée sur shinyapps.io :
👉 **[Lien vers l'application](https://votre-nom.shinyapps.io/projet-ventes/)**

Elle comporte 4 onglets :
- **Vue d'ensemble** : indicateurs clés (CA, transactions, panier moyen, clients uniques)
- **Analyse temporelle** : évolution du CA avec moyenne mobile paramétrable
- **Répartition géographique** : carte choroplèthe (leaflet) + tableau détaillé
- **Segments clients** : graphique radar par cluster (CAH) + filtre par segment

---

## 📊 Jeu de données

Fichier `ventes.csv` — transactions fictives sur 2 ans.

| Variable | Type | Description |
|----------|------|-------------|
| `date` | Date | Date de la vente (AAAA-MM-JJ) |
| `produit` | Caractère | Nom du produit |
| `categorie` | Facteur | Type de produit (A, B, C) |
| `prix_unitaire` | Numérique | Prix unitaire en euros |
| `quantite` | Entier | Nombre d'unités vendues |
| `region` | Facteur | Région (Nord, Sud, Est, Ouest) |
| `client_id` | Caractère | Identifiant client |
| `promotion` | Booléen | Présence d'une promotion (Oui/Non) |

---

## ⚖️ Barème

| Critère | Poids |
|---------|-------|
| Qualité de l'analyse statistique | 20% |
| Visualisations | 20% |
| Utilisation des fonctions prédéfinies | 15% |
| Programmation et automatisation | 15% |
| Documents produits | 15% |
| Application Shiny | 15% |

---

## 👤 Auteur

COULIBALY Zié Yaya — L2 Big Data, Session 2026
