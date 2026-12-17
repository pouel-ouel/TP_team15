library(data.table)

variables <- readRDS("./data/variables.rds")

# Backward elimination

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

# Position des variables dans le jeu de données
x <- c(6, 12:61, 63:66)
y <- 62
backward_elimination(x, y, as.data.frame(variables), 0.05)

# Modèle complet
exclusions <- c("log_revenue", "revenue", "budget", "title", "release_date",
                "original_language", "genres", "production_companies",
                "vote_average", "vote_count", "popularity", "English")

# Garder seulement les variables nécessaires
predicteurs <- setdiff(names(variables), exclusions)

# Exprimer le modèle du logarithme du revenue en fonction des autres variables
formule <- as.formula(paste("log_revenue ~",
                            paste0("`", predicteurs, "`", collapse = " + ")))

# Informations importantes du modèle
model  <- lm(formule, data = variables)
(summary_model <- summary(model))

# Modèle final
exclusions_finales <- c("log_revenue", "revenue", "budget", "title", "release_date",
                        "original_language", "genres", "production_companies",
                        "vote_average", "vote_count", "popularity", "English",
                        "Mystery", "StuioCanal", "Autres_production_companies",
                        "Horror", "`Canal+`")

# Garder seulement les variables nécessaires
predicteurs_finaux <- setdiff(names(variables), exclusions_finales)

# Exprimer le modèle du logarithme du revenue en fonction des autres variables
formule <- as.formula(paste("log_revenue ~",
                            paste0("`", predicteurs_finaux, "`", collapse = " + ")))

# Informations importantes du modèle
model_final  <- lm(formule, data = variables)
(summary_model_final <- summary(model_final))
