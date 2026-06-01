test_moyenne_theorique_hypotetique_grand_echantillons <- function(donnees, mu0, alpha = 0.05, type = "bilateral") {
  
  n <- length(donnees)
  moyenne_obs <- mean(donnees)
  ecart_type <- sd(donnees)
  z_obs <- (moyenne_obs - mu0) / (ecart_type / sqrt(n))
  
 
  z_critique <- NULL
  zone_non_rejet <- ""
  
  if (type == "bilateral") {
    z_critique <- qnorm(1 - alpha/2) 
    p_val <- 2 * (1 - pnorm(abs(z_obs)))
    zone_non_rejet <- paste("ZnrH0 = [", round(-z_critique, 4),";" ,round(z_critique, 4),"]")
    decision <- ifelse(abs(z_obs) > z_critique, "Rejet de H0", "accepter H0")
    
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
   
  resultats <- list(
    "Test" = type,
    "alphe" = alpha,
    "Z_observe" = round(z_obs, 4),
    "Valeur_Critique" = round(z_critique, 4),
    "Zone_de_non_Rejet_H0" = zone_non_rejet,
    "P_Value" = round(p_val, 5),
    "Decision" = decision
  )
  
  return(resultats)
}



x <-c(13.840905,  9.586922, 10.792238, 12.740471,  8.197999,  8.78,  9.756355, 11.304141, 14.477804, 11.451605, 12.324761,
      11.870786, 10.589526, 14.724395,  9.806974, 11.543133, 11.304344, 13.064257, 15.214469, 13.027629, 14.764746, 13.526194,
      10.750831, 12.163088, 14.752158,  8.877468, 12.649541, 11.686419, 13.755568, 13.500333, 12.602107, 14.985622,  8.949012,
      13.821435,  8.840936)
tt <- test_moyenne_theorique_hypotetique_grand_echantillons(donnees = x , mu0 = 9 ,alpha = 0.05 )

for (a in tt){
  print(a)
}
