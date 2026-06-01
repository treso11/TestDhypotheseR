test_anova_twoway_no_rep <- function(donnees, facteur1, facteur2, alpha = 0.05) {
  # Modèle additif (sans interaction : +)
  modele <- aov(donnees ~ facteur1 + facteur2)
  res <- summary(modele)[[1]]
  
  # Retourne les résultats pour les deux facteurs
  return(data.frame(
    Facteur = c(deparse(substitute(facteur1)), deparse(substitute(facteur2))),
    F_obs = round(res$`F value`[1:2], 4),
    P_Value = round(res$`Pr(>F)`[1:2], 5),
    Decision = ifelse(res$`Pr(>F)`[1:2] <= alpha, "Significatif", "Non-significatif")
  ))
}