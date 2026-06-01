test_kruskal_wallis <- function(donnees, groupes, alpha = 0.05) {
  # 1. Exécution du test natif
  test_brut <- kruskal.test(donnees ~ groupes)
  
  # 2. Extraction des statistiques
  h_obs <- test_brut$statistic
  df <- test_brut$parameter
  p_val <- test_brut$p.value
  
  # 3. Calcul du point critique (Loi du Khi-deux)
  val_critique <- qchisq(1 - alpha, df)
  
  # 4. Construction du retour
  return(list(
    Test = "Kruskal-Wallis (ANOVA non paramétrique)",
    H_observe = round(unname(h_obs), 4),
    Degres_Liberte = df,
    Valeur_Critique = round(val_critique, 4),
    P_Value = round(p_val, 5),
    Decision = ifelse(p_val <= alpha, 
                      "Rejet de H0 (Au moins un groupe diffère)", 
                      "Non-rejet de H0 (Pas de différence significative)")
  ))
}