# Documentation du code utilisé pour générer les graphiques utilisés pour le rapport
source("./analyse/model_complet.R")
library(ggplot2)
library(dplyr)
library(tidyr)

# Graphiques généraux de résidus
plot(model_1)

# --- IA : Chat GPT a été utilisé pour proposer ce bloc ---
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

# Séparer les genres de chaque film
genres_long <- variables %>%
    select(title, genres, log_revenue) %>%
    separate_rows(genres, sep = ",\\s") %>%
    rename(genre = genres) %>%
    filter(!is.na(genre), genre != "")

# Conserver les genres ayant au moins 50 films
genres_frequents <- genres_long %>%
    count(genre) %>%
    filter(n >= 50) %>%
    pull(genre)
genres_long <- genres_long %>%
    filter(genre %in% genres_frequents)

# Créer le graphique
ggplot(genres_long, aes(
    x = reorder(genre, log_revenue, median),
    y = log_revenue
)) +
    geom_boxplot() +
    labs(
        title = "Revenus selon le genre des films",
        x = "Genre",
        y = "Logarithme des revenus"
    ) +
    theme_minimal() +
    coord_flip()

# Séparer les compagnies de production
compagnies_long <- variables %>%
    select(title, production_companies, log_revenue) %>%
    separate_rows(production_companies, sep = ",\\s") %>%
    rename(compagnie = production_companies) %>%
    filter(!is.na(compagnie), compagnie != "")

# Identifier les 10 compagnies les plus fréquentes
top_compagnies <- compagnies_long %>%
    count(compagnie, sort = TRUE) %>%
    slice_head(n = 10) %>%
    pull(compagnie)

# Conserver uniquement ces compagnies
compagnies_long <- compagnies_long %>%
    filter(compagnie %in% top_compagnies)

# Créer le boxplot
ggplot(compagnies_long, aes(
    x = reorder(compagnie, log_revenue, median),
    y = log_revenue
)) +
    geom_boxplot() +
    labs(
        title = "Revenus selon la compagnie",
        x = "Compagnie de production",
        y = "Logarithme des revenus"
    ) +
    theme_minimal() +
    coord_flip()

# Créer la matrice de corrélation des variables explicatives

# Choisir les variables numériques à corréler
vars_num <- variables %>%
    select(log_budget, popularity, log_vote_count,
           vote_average, runtime, time_gap)

# Matrice de corrélation
cor_mat <- cor(vars_num, use = "complete.obs")

# Format long pour ggplot
cor_long <- as.data.frame(as.table(cor_mat))
names(cor_long) <- c("Var1", "Var2", "value")

ggplot(cor_long, aes(Var1, Var2, fill = value)) +
    geom_tile(
        color = "white",
        linewidth = 1.5,
        width = 0.85,
        height = 0.85
    ) +
    geom_text(
        aes(label = sprintf("%.2f", value)),
        size = 3.5
    ) +
    scale_fill_gradient2(
        low = "#2166AC",
        mid = "white",
        high = "#B2182B",
        midpoint = 0,
        limits = c(-1, 1)
    ) +
    coord_fixed() +
    labs(
        title = "Matrice de corrélation des variables explicatives",
        x = NULL,
        y = NULL,
        fill = "Corrélation"
    ) +
    theme_minimal() +
    theme(
        axis.text.x = element_text(
            angle = 45, hjust = 1, size = 11
        ),
        axis.text.y = element_text(size = 11),
        plot.title = element_text(size = 14, hjust = 0.5),
        panel.grid = element_blank()
    )

# Graphique d'exemple d'interaction entre le log-revenue et certains genres
data_long <- variables %>%
    pivot_longer(
        cols = c(Action, Drama, Adventure),
        names_to = "genre",
        values_to = "indicatrice"
    ) %>%
    filter(indicatrice == 1)

ggplot(data_long, aes(x = log_budget, y = log_revenue, color = genre)) +
    geom_point() +
    geom_smooth(method = "lm", se = FALSE)

# --- Fin du bloc d'aide par l'IA ---
