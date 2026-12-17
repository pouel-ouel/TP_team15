# Sélection régressive selon le R² ajusté (régression linéaire avec constante).
# Exécuter depuis la racine du projet. Aucune bibliothèque supplémentaire.

elimination_regressive <- function(donnees, reponse, groupes,
                                   par_bloc = FALSE, afficher = TRUE,
                                   tolerance = 1e-12) {
    # 1. Définir ce qu'on peut retirer à chaque étape.
    donnees <- as.data.frame(donnees)
    vars <- unlist(groupes, use.names = FALSE)
    if (anyNA(vars) || anyDuplicated(vars) || reponse %in% vars) {
        stop("Vérifier les groupes : colonne manquante, répétée ou égale à la réponse.")
    }
    if (!is.finite(tolerance) || tolerance < 0) stop("Tolérance invalide.")
    if (!par_bloc) groupes <- setNames(as.list(vars), vars)
    if (length(groupes) && (is.null(names(groupes)) || anyNA(names(groupes)) ||
                            any(names(groupes) == "") || anyDuplicated(names(groupes)))) {
        stop("Chaque bloc doit avoir un nom distinct.")
    }
    retenus <- names(groupes)

    # 2. Garder exactement les mêmes films pour tous les modèles.
    colonnes <- c(reponse, vars)
    absentes <- setdiff(colonnes, names(donnees))
    if (length(absentes)) stop("Colonnes absentes : ", paste(absentes, collapse = ", "))
    d <- donnees[, colonnes, drop = FALSE]
    ok <- complete.cases(d)
    for (x in d) {
        if (is.numeric(x)) ok <- ok & is.finite(x)
    }
    d <- d[ok, , drop = FALSE]
    if (afficher) cat(nrow(d), "observations retenues sur", nrow(donnees), "\n")
    if (nrow(d) < 2 || !is.numeric(d[[reponse]]) || var(d[[reponse]]) == 0) {
        stop("Il faut au moins deux observations et une réponse numérique non constante.")
    }

    # Les accents, espaces et signes de ponctuation des noms sont protégés.
    ajuster <- function(selection) {
        noms <- unlist(groupes[selection], use.names = FALSE)
        rhs <- if (length(noms)) paste0("`", noms, "`", collapse = " + ") else "1"
        formule <- as.formula(paste0("`", reponse, "` ~ ", rhs), env = baseenv())
        lm(formule, data = d, na.action = na.fail)
    }
    r2_ajuste <- function(modele) {
        if (df.residual(modele) <= 0) stop("Trop de paramètres pour le nombre de films.")
        summary(modele)$adj.r.squared
    }

    # 3. Commencer avec le modèle complet.
    courant <- ajuster(retenus)
    score <- r2_ajuste(courant)
    historique <- data.frame(etape = 0L, retrait = NA_character_,
                             R2_ajuste = score, gain = 0)
    comparaisons <- list()

    while (length(retenus) > 0) {
        # Tester chaque retrait possible à partir du MÊME modèle courant.
        scores <- vapply(retenus, function(nom) {
            candidat <- ajuster(setdiff(retenus, nom))
            r2_ajuste(candidat)
        }, numeric(1))

        etape <- nrow(historique)
        essais <- data.frame(retrait = retenus, R2_ajuste = unname(scores),
                             gain = unname(scores) - score)
        comparaisons[[etape]] <- essais[order(-essais$gain), , drop = FALSE]

        # Arrêter si le meilleur retrait n'améliore pas le R² ajusté.
        meilleur <- which.max(scores)
        gain <- scores[[meilleur]] - score
        if (gain <= tolerance) break

        # Retirer un seul élément, puis recommencer avec les variables restantes.
        retrait <- retenus[meilleur]
        retenus <- retenus[-meilleur]
        courant <- ajuster(retenus)
        score <- scores[[meilleur]]
        historique <- rbind(historique, data.frame(
            etape = etape, retrait = retrait, R2_ajuste = score, gain = gain
        ))
        if (afficher) {
            cat(sprintf("Étape %d | Retrait de %s | R² ajusté = %.10f | Gain = %.4g\n",
                        etape, retrait, score, gain))
        }
    }

    # Conserver la formule explicite dans l'appel du modèle final.
    courant$call$formula <- formula(courant)
    list(modele_final = courant, retenus = retenus, historique = historique,
         comparaisons = comparaisons, lignes_retenues = which(ok))
}

# Application aux données des films ---------------------------------------
variables <- as.data.frame(readRDS("./data/variables.rds"))

# Conserver les colonnes du script initial, avec English comme référence.
if (ncol(variables) < 60) stop("Vérifier les positions des indicatrices dans variables.")
groupes <- list(
    runtime    = "runtime",
    genre      = names(variables)[12:30],
    compagnie  = names(variables)[31:50],
    langue     = setdiff(names(variables)[52:60], "English"),
    budget     = "log_budget",
    popularity = "log_popularity",
    vote_count = "log_vote_count",
    vote_avg   = "log_vote_average"
)
reponse <- "log_revenue"

# Créer uniquement les logarithmes manquants. Les valeurs non positives
# n'ont pas de log fini et sont exclues de tous les modèles.
for (nom in c("budget", "revenue", "popularity", "vote_count", "vote_average")) {
    cible <- paste0("log_", nom)
    if (!cible %in% names(variables) && nom %in% names(variables)) {
        x <- variables[[nom]]
        x[!is.finite(x) | x <= 0] <- NA_real_
        variables[[cible]] <- log(x)
    }
}

# FALSE : une colonne à la fois. TRUE : un bloc entier à la fois.
resultat <- elimination_regressive(variables, reponse, groupes, par_bloc = FALSE)
films_retenus <- variables[resultat$lignes_retenues, , drop = FALSE]
modele_final <- resultat$modele_final
# Permet de vérifier un retrait avec update() sur les mêmes films.
modele_final$call$data <- quote(films_retenus)
retenus <- resultat$retenus
historique <- resultat$historique

print(historique, digits = 10, row.names = FALSE)
print(retenus)
print(summary(modele_final))

# Pour examiner tous les retraits testés à la première étape :
# print(resultat$comparaisons[[1]], digits = 10, row.names = FALSE)
# Comparer directement les R² ajustés du modèle complet et du modèle final :
# historique[c(1, nrow(historique)), ]
