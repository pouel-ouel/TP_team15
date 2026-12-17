library(data.table)

variables <- readRDS("./data/variables.rds")

# 1. Définir les blocs de variables
noms_compagnies <- names(variables)[31:50]
noms_genres     <- names(variables)[12:30]
noms_langues    <- setdiff(names(variables)[52:60], "English")

groupes <- list(
    runtime    = "runtime",
    genre      = noms_genres,
    compagnie  = noms_compagnies,
    langue     = noms_langues,
    budget     = "log_budget",
    popularity = "log_popularity",
    vote_count = "log_vote_count",
    vote_avg   = "log_vote_average"
)

reponse <- "log_revenue"
alpha   <- 0.05                      # niveau de confiance 95 %

# 2. Fonction pour construire et ajuster un modèle à partir des blocs retenus
ajuster <- function(blocs) {
    vars <- unlist(groupes[blocs])
    rhs  <- if (length(vars) == 0) "1" else paste0("`", vars, "`", collapse = " + ")
    lm(as.formula(paste0("`", reponse, "` ~ ", rhs)), data = variables)
}

retenus <- names(groupes)
repeat {
    complet <- ajuster(retenus)
    pvals <- sapply(retenus, function(b) {
        anova(ajuster(setdiff(retenus, b)), complet)$`Pr(>F)`[2]
    })
    print(round(pvals, 4))                 # pour voir ce qui se passe
    if (anyNA(pvals)) stop("p-values NA : colinéarité dans un bloc")

    pire <- names(which.max(pvals))
    if (pvals[pire] > alpha) {
        cat("Retrait de :", pire, "\n")
        retenus <- setdiff(retenus, pire)
    } else break
    if (length(retenus) == 0) break
}

# 4. Résultat
modele_final <- ajuster(retenus)
retenus
summary(modele_final)
