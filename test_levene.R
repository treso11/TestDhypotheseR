test_levene_robuste <- function(donnees, groupes, alpha = 0.05) {
  # Vérification du package
  if (!requireNamespace("car", quietly = TRUE)) {
    stop("Le package 'car' est nécessaire. Installe-le avec install.packages('car')")
  }
  
  # Exécution du test (centré sur la médiane par défaut pour la robustesse)
  test_brut <- car::leveneTest(donnees ~ groupes)
  
  # Extraction des valeurs (la structure de l'objet de car est un data.frame)
  f_obs <- test_brut$`F value`[1]
  df1   <- test_brut$Df[1]
  df2   <- test_brut$Df[2]
  p_val <- test_brut$`Pr(>F)`[1]
  
  # Point critique (C'est un test de Fisher unilatéral à droite par nature)
  f_critique <- qf(1 - alpha, df1, df2)
  
  return(list(
    Test = "Test de Levene (Égalité des variances)",
    F_observe = round(f_obs, 4),
    Degres_Liberte = paste(df1, "et", df2),
    Valeur_Critique = round(f_critique, 4),
    P_Value = round(p_val, 5),
    Decision = ifelse(p_val <= alpha, "Rejet de H0 (Variances inégales)", "Non-rejet de H0 (Variances égales)")
  ))
}