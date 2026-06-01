test_correlation_kendall <- function(x, y, alpha = 0.05, type = "bilateral") {
  # 1. Vérification du type de test pour R
  type_r <- switch(type,
                   "bilateral" = "two.sided",
                   "gauche"    = "less",
                   "droite"    = "greater")
  
  # 2. Exécution du test natif
  # Note : R utilise une version exacte pour les petits n sans ex-aequo
  test_brut <- cor.test(x, y, method = "kendall", alternative = type_r)
  
  # 3. Extraction des données
  tau_obs <- test_brut$estimate # Le coefficient de corrélation de Kendall
  z_stat <- test_brut$statistic # La statistique de test (souvent notée z ou T)
  p_val <- test_brut$p.value
  
  # 4. Calcul de la décision
  # La fonction universelle peut être adaptée, mais ici on utilise la p-value
  # car la distribution exacte de Kendall est complexe pour les petits n.
  decision <- ifelse(p_val <= alpha, "Rejet de H0", "Non-rejet de H0")
  
  # 5. Retour des résultats
  return(list(
    Test = "Corrélation de Kendall (Tau)",
    Coefficient_Tau = round(unname(tau_obs), 4),
    Stat_observee = round(unname(z_stat), 4),
    P_Value = round(p_val, 5),
    Decision = decision
  ))
}