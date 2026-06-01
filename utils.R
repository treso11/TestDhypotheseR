evaluer_decision <- function(stat_obs, alpha, type, func_critique, func_pval) {
  
  if (type == "bilateral") {
    val_critique <- func_critique(1 - alpha/2)
    p_val <- 2 * (1 - func_pval(abs(stat_obs)))
    zone_non_rejet <- paste("ZnrH0 = [", round(-val_critique, 4), ";", round(val_critique, 4),"]")
    decision <- ifelse(abs(stat_obs) > val_critique, "Rejet de H0", "Accepter H0")
    
  } else if (type == "gauche") {
    val_critique <- func_critique(alpha)
    p_val <- func_pval(stat_obs)
    zone_non_rejet <- paste("ZnrH0", round(val_critique, 4))
    decision <- ifelse(stat_obs < val_critique, "Rejet de H0", "Accepter H0")
    
  } else if (type == "droite") {
    val_critique <- func_critique(1 - alpha)
    p_val <- 1 - func_pval(stat_obs)
    zone_non_rejet <- paste("ZnrH0 >", round(val_critique, 4))
    decision <- ifelse(stat_obs > val_critique, "Rejet de H0", "Accepter H0")
    
  } else {
    stop("Type de test invalide. Utilisez 'bilateral', 'gauche' ou 'droite'.")
  }
  
  return(list(
    Valeur_Critique = round(val_critique, 4),
    Zone_de_Rejet = zone_rejet,
    P_Value = round(p_val, 4),
    Decision = decision
  ))
}
