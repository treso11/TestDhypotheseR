test_anova_twoway_with_rep <- function(donnees, facteur1, facteur2, alpha = 0.05) {
  # Modèle avec interaction (symbole : *)
  modele <- aov(donnees ~ facteur1 * facteur2)
  res <- summary(modele)[[1]]
  
  # On extrait les 3 lignes : Facteur1, Facteur2, et l'Interaction
  resultats <- data.frame(
    Effet = c("Facteur 1", "Facteur 2", "Interaction"),
    F_obs = round(res$`F value`[1:3], 4),
    P_Value = round(res$`Pr(>F)`[1:3], 5),
    Decision = ifelse(res$`Pr(>F)`[1:3] <= alpha, "Rejet H0", "Non-rejet H0")
  )
  
  return(resultats)
}