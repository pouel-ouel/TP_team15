library("readr")
library("dplyr")
library("tidyr")

## Avant de lancer le code, il faut télécharger le dataset manuellement car il
## dépasse largement, même compressé, la limite de 100 Mo de GitHub
## -> https://www.kaggle.com/datasets/asaniczka/tmdb-movies-dataset-2023-930k-movies/data

data <- read.csv("data/TMDB_movie_dataset_v11.csv")

## Nombre initial d'observations ---

nrow(data)

## Vérification des doublons ---

# Nombre de lignes identiques

sum(duplicated(data))

# Nombre d'identifiants dupliqués

sum(duplicated(data$id))

# Retrait des lignes identiques

data <- distinct(data)

# Vérification des identifiants encore dupliqués

sum(duplicated(data$id))

## Vérification des valeurs manquantes ---

colSums(is.na(data))

## Vérification des valeurs égales à zéro ---

sapply(data[sapply(data, is.numeric)], function(x) {
  sum(x == 0, na.rm = TRUE)
})

## Filtrage des données ---

data_clean <- data %>%
  filter(if_all(where(is.numeric), ~ . != 0))

# on enlève les films dont le revenu est négatif

data_clean1 <- data_clean %>% filter(revenue >= 0)

## Il y a beaucoup de films ayant un budget de 1$, qui est une donnée entrée
## lorsque le budget était inconnu, soit l'équivalent d'un 0

data_clean2 <- data_clean1 %>% filter(budget > 10)

## Retrait des films ayant un budget et un revenu identiques en raison
## de leur fiabilité incertaine

data_clean3 <- data_clean2 %>% filter(budget != revenue)

## Il y a des films ayant un revenue anormalement plus élevé que leur budget
## (d'ordre de 100 000 fois plus élevé), on les retire

data_clean4 <- data_clean3 %>% filter(revenue < budget * 1e5)

## On enlève les films ayant très peu de votes, ce qui nous empêcherais
## d'utiliser la variable de note moyenne

data_clean5 <- data_clean4 %>% filter(vote_count > 30)

## On enlève les colonnes inutiles

data_clean5 <- select(data_clean5, -id, -status, -adult, -backdrop_path,
                      -homepage, -imdb_id, -original_title, -overview,
                      -poster_path, -tagline, -production_countries,
                      -spoken_languages, -keywords)

## Nombre de films enlevés ou suspectés par étape de filtrage ---

#1 Retrait lors du nettoyage des zéros

nrow(data) - nrow(data_clean)

#2 Retrait du film ayant un revenu négatif

nrow(data_clean) - nrow(data_clean1)

#3 Retrait des films ayant un budget irréaliste (Inférieurs à 10)

nrow(data_clean1) - nrow(data_clean2)

#4 Retrait de films ayant des données de revenu et budget suspects

nrow(data_clean2) - nrow(data_clean3)

#5 Retrait de films ayant une donnée de revenue enregistrée de façon erronée

nrow(data_clean3) - nrow(data_clean4)

#6 Retrait de films ayant un nombre de vote trop faible

nrow(data_clean4) - nrow(data_clean5)


# Création du jeu de données à analyser

films <- data_clean5

# Nombre final d'observations

nrow(films)

# Nombre de variables possibles

ncol(films)

# Sauvegarder le data

saveRDS(films, "./data/films.rds")
