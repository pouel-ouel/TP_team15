library(data.table)

variables <- readRDS("./data/variables.rds")

# Backward elimination ---

# Fonction présente dans les diapositives de cours

backward_elimination <- function(position_of_each_x_vars, position_of_y, dataset, alpha=0.05) {
    # Initialisation des variables X dans le modèle
    current_predictors <- position_of_each_x_vars
    current_predictors_names <- names(dataset)[position_of_each_x_vars]

    # Nom de la variable Y et formula pour lm
    response_var <- names(dataset)[position_of_y]
    f<-as.formula(paste(response_var,"~."))

    # Itérer jusqu'à ce qu'il ne soit plus possible d'exclure de variables
    while (length(current_predictors) > 0) {
        # Fitter le modèle

        current_model <- lm(f, data = dataset[,c(current_predictors,position_of_y), drop=FALSE])
        model_summary <- summary(current_model)

        # Trouver la pire variable (celle avec le plus grans p-value des tests t de Student)
        p_values <- model_summary$coefficients[-1, 4]  # p-values (sauf pour beta0)
        variables_names <- names(p_values)
        max_p_value <- max(p_values)
        max_p_value_variable_name <- variables_names[which.max(p_values)]

        # Vérifier si le plus grand p-value est supérieur à alpha
        if (max_p_value > alpha) {
            # Retirer la pire variable du modèle
            max_p_index <- which(current_predictors_names == max_p_value_variable_name)
            current_predictors <- current_predictors[-max_p_index]
            current_predictors_names <- current_predictors_names[-max_p_index]
            cat("Retrait de la variable :", max_p_value_variable_name, " avec p-value: ",max_p_value,"\n")
        } else {
            break
        }
    }
    # Retourner le modèle final
    final_model <- lm(f, data = dataset[,c(current_predictors,position_of_y), drop=FALSE])
    return(final_model)
}

# Position des variables dans le jeu de données (numéros de colonnes)
x <- c(6, 12:61, 63:66)
y <- 62

backward_elimination(x, y, as.data.frame(variables), 0.05)

# Retrait des variables suivantes :
# Mystery (Modalité de genre)
# StuidoCanal (Modalité de compagnie de production)
# Autres_production_companies (Modalité de compagnie de production)
# Horror (Modalité de genre)
# Canal+ (Modalité de compagnie de production)

# Modèle complet (Modèle 1) ---

exclusions <- c("log_revenue", "revenue", "budget", "title", "release_date",
                "original_language", "genres", "production_companies",
                "log_vote_average", "vote_count", "popularity", "English")

# Garder seulement les variables nécessaires

predicteurs <- setdiff(names(variables), exclusions)

# Exprimer le modèle du logarithme du revenue en fonction des autres variables

formule <- as.formula(paste("log_revenue ~",
                            paste0("`", predicteurs, "`", collapse = " + ")))

# Informations importantes du modèle

model_1  <- lm(formule, data = variables)
summary(model_1)

# Modèle avec backward elimination (Modèle 2) ---

exclusions <- c("log_revenue", "revenue", "budget", "title", "release_date",
                "original_language", "genres", "production_companies",
                "log_vote_average", "vote_count", "popularity", "English",
                "Mystery", "StuioCanal", "Autres_production_companies",
                "Horror", "`Canal+`")

# Garder seulement les variables nécessaires

predicteurs_finaux <- setdiff(names(variables), exclusions)

# Exprimer le modèle du logarithme du revenue en fonction des autres variables

formule <- as.formula(paste("log_revenue ~",
                            paste0("`", predicteurs_finaux, "`", collapse = " + ")))


# Informations importantes du modèle

model_2  <- lm(formule, data = variables)
summary(model_2)

# Modèle avec la transformation logarithmique de la note moyenne (Modèle 3) ---

exclusions <- c("log_revenue", "revenue", "budget", "title", "release_date",
                "original_language", "genres", "production_companies",
                "vote_average", "vote_count", "popularity", "English",
                "Mystery", "StuioCanal", "Autres_production_companies",
                "Horror", "`Canal+`")

# Garder seulement les variables nécessaires

predicteurs <- setdiff(names(variables), exclusions)

# Exprimer le modèle du logarithme du revenue en fonction des autres variables

formule <- as.formula(paste("log_revenue ~",
                            paste0("`", predicteurs, "`", collapse = " + ")))

# Informations importantes du modèle

model_3  <- lm(formule, data = variables)
summary(model_3)

# Modèle avec la transformation logarithmique de la note moyenne et interactions multiples (Modèle 4)

exclusions <- c("log_revenue", "revenue", "budget", "title", "release_date",
                "original_language", "genres", "production_companies",
                "vote_average", "vote_count", "popularity", "English",
                "Mystery", "StuioCanal", "Autres_production_companies",
                "Horror", "`Canal+`")

predicteurs <- setdiff(names(variables), exclusions)

# --- IA : Claude a été utilisé pour proposer ce bloc ---
# Utilisation : proposer la façon d'inclure les interactions entre variables
# Vérification : résultats vérifiés par l'équipe

# Noms des modalités des variables catégorielles qui sont la source d'interactions

genres    <- intersect(names(variables)[12:30], predicteurs)
langues   <- intersect(names(variables)[31:50], predicteurs)
compagnie <- intersect(names(variables)[51:60], predicteurs)

# Termes faisant partie de la formule du modèle

termes_inter_genre     <- paste0("log_budget:`", genres,    "`")
termes_inter_langue    <- paste0("log_budget:`", langues,   "`")
termes_inter_compagnie <- paste0("log_budget:`", compagnie, "`")

# Terme complet

termes_inter <- c(termes_inter_genre, termes_inter_langue, termes_inter_compagnie)

# Exprimer le modèle du logarithme du revenue en fonction des autres variables

formule <- as.formula(paste("log_revenue ~",
                            paste0("`", predicteurs, "`", collapse = " + "),
                            "+", paste(termes_inter, collapse = " + ")))

# Informations importantes du modèle

model_4 <- lm(formule, data = variables)
summary(model_4)

# Test de comparaison supplémentaire des modèles (test de Fisher partiel et SSE)
anova(model_3, model_4)
anova(model_2, model_4)
anova(model_1, model_4)

# --- Fin du bloc d'aide par l'IA ---
