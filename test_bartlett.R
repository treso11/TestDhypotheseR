test_bartlett_homogeneite <- function(donnees, groupes, alpha = 0.05) {
  # 1. Exécution du test natif
  # La formule 'donnees ~ groupes' est la syntaxe standard en R
  test_brut <- bartlett.test(donnees ~ groupes)
  
  # 2. Extraction des résultats
  khi2_obs <- test_brut$statistic
  df <- test_brut$parameter
  p_val <- test_brut$p.value
  
  # 3. Calcul du point critique (Loi du Khi-deux, test toujours à droite)
  val_critique <- qchisq(1 - alpha, df)
  
  # 4. Construction du retour
  return(list(
    Test = "Test de Bartlett (Homogénéité des variances)",
    Chi2_observe = round(unname(khi2_obs), 4),
    Degres_Liberte = df,
    Valeur_Critique = round(val_critique, 4),
    P_Value = round(p_val, 5),
    Decision = ifelse(p_val <= alpha, 
                      "Rejet de H0 (Variances inégales)", 
                      "Non-rejet de H0 (Variances égales)")
  ))
}