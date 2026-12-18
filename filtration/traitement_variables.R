## Traitement des données catégorielles ---
library(data.table)
library(lubridate)

source("./filtration/categories_ind.R")

films <- readRDS("./data/films.rds")

## Genres ---

data_genres <- categories_ind("genres", films, 50)

## Compagnie de production ---

# Attention : cette ligne de code prend environ 10 minutes à rouler
data_prod <- categories_ind("production_companies", films, 100)

## Langue originale ---

data_langues <- categories_ind("original_language", films, 50)

# --- IA : Claude a été utilisé pour proposer ce bloc ---
# Utilisation : association des codes de langues en noms complets
# Vérification : résultats vérifiés par l'équipe

noms_langues <- c(en = "English", ko = "Korean", fr = "French", ja = "Japanese",
                  it = "Italian", es = "Spanish", hi = "Hindi", zh = "Chinese",
                  ru = "Russian")

anciens <- intersect(names(noms_langues), names(data_langues))
setnames(data_langues, anciens, noms_langues[anciens])

# --- Fin du bloc d'aide par l'IA ---

caracteristiques <- names(films)

# Regrouper toutes les informations en un seul tableau

variables <- merge.data.frame(data_genres,
                              data_prod,
                              by = caracteristiques)

variables <- merge.data.frame(variables,
                              data_langues,
                              by = caracteristiques)

## Traitement des données quantitatives ---

# Transformation logarithmique des montants d'argent

variables <- as.data.table(variables)

variables[, `:=`("log_budget" = log(budget),
                 "log_revenue" = log(revenue),
                 "log_popularity" = log(popularity),
                 "log_vote_count" = log(vote_count),
                 "log_vote_average" = log(vote_average))]

# Ajout de la variable du nombre d'années de la sortie basé une date de référence

debut_periode <- as.Date(range(variables$release_date)[1])

variables[, "time_gap" := time_length(as.Date(release_date) - debut_periode, "years")]

# Sauvegarder les variables regroupées nécessaires pour le modèle

saveRDS(variables, "./data/variables.rds")

