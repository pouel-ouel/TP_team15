library(data.table)

# Data de toutes variables en jeu
variables <- readRDS("./data/variables.rds")

# --- IA : Claude a été utilisé pour proposer ce bloc ---
# Utilisation : générer le modèle et lister les coefficients
# Vérification : résultats vérifiés par l'équipe

# On veut r - 1 modalités de variables indicatrices par catégorie
# Or, ce concept est valide lorsque les données peuvent aller dans une seule modalité dans la catégorie
# Ainsi, on choisit une classe de base seulement pour la langue d'origine, car il n'y a qu'une seule langue par film
# La classe de base est celle avec la plus grande fréquence

# Classe de base pour la langue
frequence_langue <- variables[, lapply(.SD, sum), .SDcols = 51:60]
names(frequence_langue)[which.max(frequence_langue)]
# On choisit donc le genre "English", qu'on exclu donc du modèle



# On exclu les colonnes qui ne sont pas des variables
# On exclu aussi la classe de base des langues
# Finalement, on enlève "Autres_genres" parce que toutes les indicatrices sont à "0",
# donc il n'est pas possible d'avoir un coefficient attribué

exclusions <- c("log_revenue", "revenue", "budget", "title", "release_date",
                "original_language", "genres", "production_companies",
                "English", "Autres_genres")

# Garder seulement les variables nécessaires
predicteurs <- setdiff(names(variables), exclusions)

# Exprimer le modèle du logarithme du revenue en fonction des autres variables
formule <- as.formula(paste("log_revenue ~",
                            paste0("`", predicteurs, "`", collapse = " + ")))

# Informations importantes du modèle
model  <- lm(formule, data = variables)
summary(model)

# --- Fin du bloc d'aide par l'IA ---

plot(model)

# Il reste à choisir le modèle optimal (quelles variables enlever ou ajouter, etc.)
