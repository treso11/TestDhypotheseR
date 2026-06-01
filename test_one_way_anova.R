test_anova_oneway <- function(donnees, groupes, alpha = 0.05) {
  # Modèle linéaire : la variable 'donnees' expliquée par le facteur 'groupes'
  modele <- aov(donnees ~ groupes)
  res <- summary(modele)[[1]]
  
  f_obs <- res$`F value`[1]
  df1 <- res$Df[1] # Degrés de liberté inter-groupes
  df2 <- res$Df[2] # Degrés de liberté résiduels
  p_val <- res$`Pr(>F)`[1]
  
  f_critique <- qf(1 - alpha, df1, df2)
  
  return(list(
    Test = "One-Way ANOVA",
    F_observe = round(f_obs, 4),
    DF = paste(df1, "et", df2),
    Valeur_Critique = round(f_critique, 4),
    P_Value = round(p_val, 5),
    Decision = ifelse(p_val <= alpha, "Rejet de H0 (Moyennes différentes)", "Non-rejet de H0")
  ))
}