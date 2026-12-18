library(data.table)

# Data de toutes variables en jeu

variables <- readRDS("./data/variables.rds")

# --- IA : Claude a été utilisé pour proposer ce bloc ---
# Utilisation : générer le modèle et lister les coefficients
# Vérification : résultats vérifiés par l'équipe

# Classe de base pour la langue

frequence_langue <- variables[, lapply(.SD, sum), .SDcols = 51:60]

names(frequence_langue)[which.max(frequence_langue)]

# On choisit donc le genre "English", qu'on exclu donc du modèle

# On exclu les colonnes qui ne sont pas des variables
# On exclu aussi la classe de base des langues

exclusions <- c("log_revenue", "revenue", "budget", "title", "release_date",
                "original_language", "genres", "production_companies",
                "vote_count", "vote_average", "popularity", "English")

# Garder seulement les variables nécessaires

predicteurs <- setdiff(names(variables), exclusions)

# Exprimer le modèle du logarithme du revenue en fonction des autres variables

formule <- as.formula(paste("log_revenue ~",
                            paste0("`", predicteurs, "`", collapse = " + ")))

# Informations importantes du modèle

model_1  <- lm(formule, data = variables)
summary(model_1)

# --- Fin du bloc d'aide par l'IA ---
