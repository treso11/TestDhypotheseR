test_comparaison_proportion_theorique_hypothetique <- function(p_chapeau, n, p, alpha = 0.05, type = "bilateral") {
  if ((n*p)>=5 & n*(1-p)>=5) {
    sigma_p_chapeau <- sqrt((p * (1 - p)) / n)
    
    z_obs <- (p_chapeau - p) / sigma_p_chapeau
    
    z_critique <- NULL
    zone_non_rejet <- ""
    
    if (type == "bilateral") {
      z_critique <- qnorm(1 - alpha/2)
      p_val <- 2 * (1 - pnorm(abs(z_obs)))
      zone_non_rejet <- paste("ZnrH0 = [", round(-z_critique, 4),";" ,round(z_critique, 4),"]")
      decision <- ifelse(abs(z_obs) > z_critique, "Rejet de H0", "Accepter H0")
      
    } else if (type == "gauche") {
      z_critique <- qnorm(alpha)
      p_val <- pnorm(z_obs)
      zone_non_rejet <- paste("ZnrH0 <", round(z_critique, 4))
      decision <- ifelse(z_obs < z_critique, "Rejet de H0", "Accepter H0")
      
      
    } else if (type == "droite") {
      z_critique <- qnorm(1 - alpha)
      p_val <- 1 - pnorm(z_obs)
      zone_non_rejet <- paste("ZnrH0 >", round(z_critique, 4))
      decision <- ifelse(z_obs > z_critique, "Rejet de H0", "Accepter H0")
    }
    
    return(list(
      "Test" = paste("Comparaison d'une proportion a",p_chapeau*100,"% de l'échantillon", n ,"à", p*100,"%"),
      "Proportion_Obs" = round(p_chapeau, 4),
      "Z_observe" = round(z_obs, 4),
      "Valeur_Critique" = round(z_critique, 4),
      "Zone_de_non_Rejet_H0" = zone_non_rejet,
      "P_Value" = round(p_val, 4),
      "Decision" = decision
    ))
  }
}

tt = test_comparaison_proportion_theorique_hypothetique(p_chapeau = 0.50, n= 40, p= 0.65, alpha = 0.01)
print(tt)