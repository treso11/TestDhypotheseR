test_correlation_pearson <- function(x, y, alpha = 0.05, type = "bilateral") {
  # 1. Vérification du type de test pour R
  type_r <- switch(type,
                   "bilateral" = "two.sided",
                   "gauche"    = "less",
                   "droite"    = "greater")
  
  # 2. Exécution du test natif
  test_brut <- cor.test(x, y, method = "pearson", alternative = type_r)
  
  # 3. Extraction des données
  r_obs <- test_brut$estimate # Le coefficient de corrélation
  t_stat <- test_brut$statistic
  df <- test_brut$parameter
  p_val <- test_brut$p.value
  
  # 4. Calcul de la valeur critique (Loi de Student)
  # Pour un test de corrélation, on utilise les fonctions t
  t_critique <- NULL
  if (type == "bilateral") {
    t_critique <- qt(1 - alpha/2, df)
    decision <- ifelse(abs(t_stat) > t_critique, "Rejet de H0", "Non-rejet de H0")
  } else if (type == "gauche") {
    t_critique <- qt(alpha, df)
    decision <- ifelse(t_stat < t_critique, "Rejet de H0", "Non-rejet de H0")
  } else {
    t_critique <- qt(1 - alpha, df)
    decision <- ifelse(t_stat > t_critique, "Rejet de H0", "Non-rejet de H0")
  }
  
  # 5. Retour des résultats
  return(list(
    Test = "Corrélation de Pearson",
    Coefficient_r = round(unname(r_obs), 4),
    T_observe = round(t_stat, 4),
    DF = df,
    P_Value = round(p_val, 5),
    Decision = decision
  ))
}