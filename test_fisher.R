test_fisher_variances <- function(x1, x2, alpha = 0.05, type = "bilateral") {
  

  df1 <- length(x1) - 1
  df2 <- length(x2) - 1
  
  
  type_r <- switch(type,
                   "bilateral" = "two.sided",
                   "gauche"    = "less",
                   "droite"    = "greater")
  
  test_brut <- var.test(x1, x2, ratio = 1, alternative = type_r)
  
  # 3. Extraction des données
  f_obs <- test_brut$statistic
  p_val <- test_brut$p.value
  
  # 4. Calcul des zones de rejet asymétriques (Loi F)
  if (type == "bilateral") {
    # La loi n'étant pas symétrique, on a un point critique différent de chaque côté
    f_crit_gauche <- qf(alpha/2, df1, df2)
    f_crit_droite <- qf(1 - alpha/2, df1, df2)
    
    zone_rejet <- paste("F <", round(f_crit_gauche, 4), "ou F >", round(f_crit_droite, 4))
    decision <- ifelse(f_obs < f_crit_gauche | f_obs > f_crit_droite, "Rejet de H0", "Non-rejet de H0")
    
  } else if (type == "gauche") {
    f_crit <- qf(alpha, df1, df2)
    zone_rejet <- paste("F <", round(f_crit, 4))
    decision <- ifelse(f_obs < f_crit, "Rejet de H0", "Non-rejet de H0")
    
  } else if (type == "droite") {
    f_crit <- qf(1 - alpha, df1, df2)
    zone_rejet <- paste("F >", round(f_crit, 4))
    decision <- ifelse(f_obs > f_crit, "Rejet de H0", "Non-rejet de H0")
  }
  
  # 5. Résultat
  return(list(
    Test = "Fisher-Snedecor (Égalité de 2 variances)",
    F_observe = round(unname(f_obs), 4),
    Degres_Liberte = paste(df1, "et", df2),
    Zone_de_Rejet = zone_rejet,
    P_Value = round(p_val, 5),
    Decision = decision
  ))
}