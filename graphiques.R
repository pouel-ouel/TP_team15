# Documentation du code utilisé pour générer les graphiques utilisés pour le rapport
source("./model.R")
library(ggplot2)
library(dplyr)

# Graphiques générals de résidus
plot(model)

# --- IA : Claude a été utilisé pour proposer ce bloc ---
# Utilisation : générer les graphiques utiles à l'analyse
# Vérification : résultats vérifiés par l'équipe

# linéarité entre le log-revenu et le log-budget
ggplot(variables, aes(x = log_budget, y = log_revenue)) +
    geom_point(alpha = 0.3) +
    geom_smooth(method = "lm", se = TRUE, color = "red") +
    labs(
        title = "Relation entre les revenus et le budget",
        x = "Logarithme du budget",
        y = "Logarithme des revenus"
    ) +
    theme_minimal()

# linéarité entre le log-budget et la log-popularité
ggplot(variables, aes(x = log(popularity), y = log_revenue)) +
    geom_point(alpha = 0.3) +
    geom_smooth(method = "lm", se = TRUE, color = "red") +
    labs(
        title = "Relation entre les revenus et la popularité",
        x = "Logarithme de la popularité",
        y = "Logarithme des revenus"
    ) +
    theme_minimal()

# linéarité entre le log-budget et la durée
ggplot(variables, aes(x = runtime, y = log_revenue)) +
    geom_point(alpha = 0.3) +
    geom_smooth(method = "lm", se = TRUE, color = "red") +
    labs(
        title = "Relation entre les revenus et la durée du film",
        x = "Durée (minutes)",
        y = "Logarithme des revenus"
    ) +
    theme_minimal()

# linéarité entre le log-budget et la note moyenne
ggplot(variables, aes(x = vote_average, y = log_revenue)) +
geom_point(alpha = 0.3) +
    geom_smooth(method = "lm", se = TRUE, color = "red") +
    labs(
        title = "Relation entre les revenus et la note moyenne",
        x = "Note moyenne",
        y = "Logarithme des revenus"
    ) +
    theme_minimal()

# linéarité entre le log-budget et le nombre de vote
ggplot(variables, aes(x = log(vote_count), y = log_revenue)) +
    geom_point(alpha = 0.3) +
    geom_smooth(method = "lm", se = TRUE, color = "red") +
    labs(
        title = "Relation entre les revenus et le nombre de votes",
        x = "Logarithme du nombre de votes",
        y = "Logarithme des revenus"
    ) +
    theme_minimal()

# linéarité entre le log-budget et le temps écoulé depuis la sortie
ggplot(variables, aes(x = time_gap, y = log_revenue)) +
    geom_point(alpha = 0.3) +
    geom_smooth(method = "lm", se = TRUE, color = "red") +
    labs(
        title = "Relation entre les revenus et l'année de sortie",
        x = "Temps écoulé depuis le premier film (années)",
        y = "Logarithme des revenus"
    ) +
    theme_minimal()

# boxplot du log-revenu en fonction des langues originales
ggplot(variables, aes(
    x = original_language,
    y = log_revenue
)) +
    geom_boxplot() +
    labs(
        title = "Revenus selon la langue originale",
        x = "Langue originale",
        y = "Logarithme des revenus"
    ) +
    theme(axis.text.x = element_text(
        angle = 45, hjust = 1
    ))

top_langues <- variables %>%
    count(original_language, sort = TRUE) %>%
    slice_head(n = 10) %>%
    pull(original_language)
ggplot(
    filter(variables, original_language %in% top_langues),
    aes(x = reorder(original_language, log_revenue, median),
        y = log_revenue)
) +
    geom_boxplot() +
    labs(
        title = "Revenus selon les principales langues originales",
        x = "Langue originale",
        y = "Logarithme des revenus"
    ) +
    theme_minimal()

# --- Fin du bloc d'aide par l'IA ---
