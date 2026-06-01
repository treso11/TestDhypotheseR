test_correlation_spearman <- function(x, y, alpha = 0.05, type = "bilateral") {
  # 1. Configuration du type de test
  type_r <- switch(type,
                   "bilateral" = "two.sided",
                   "gauche"    = "less",
                   "droite"    = "greater")
  
  # 2. Exécution du test natif
  # Note : R affiche un avertissement s'il y a des ex-aequo (ties)
  test_brut <- cor.test(x, y, method = "spearman", alternative = type_r, exact = FALSE)
  
  # 3. Extraction des données
  rho_obs <- test_brut$estimate # Le coefficient de Spearman
  s_stat <- test_brut$statistic # La statistique S (somme des carrés des différences de rangs)
  p_val <- test_brut$p.value
  
  # 4. Décision basée sur la P-Value
  decision <- ifelse(p_val <= alpha, "Rejet de H0", "Non-rejet de H0")
  
  # 5. Retour des résultats
  return(list(
    Test = "Corrélation de Spearman (Rangs)",
    Coefficient_Rho = round(unname(rho_obs), 4),
    Stat_S = round(unname(s_stat), 4),
    P_Value = round(p_val, 5),
    Decision = decision
  ))
}