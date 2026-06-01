test_moyenne_petit_echantillons <- function(donnees, mu0, alpha = 0.05, type = "bilateral") {

  n <- length(donnees)
  ddl <- n - 1
  moyenne_obs <- mean(donnees)
  ecart_type <- sd(donnees)
  
  t_obs <- (moyenne_obs - mu0) / (ecart_type / sqrt(n))
  
  t_critique <- NULL
  zone_non_rejet <- ""
  
  if (type == "bilateral") {
    t_critique <- qt(1 - alpha/2, ddl)
    p_val <- 2 * (1 - pt(abs(t_obs), ddl))
    zone_non_rejet <- paste("ZnrH0 = [", round(-t_critique, 4), ";", round(t_critique, 4),"]")
    decision <- ifelse(abs(t_obs) > t_critique, "Rejet de H0", "Accepter H0")
    
  } else if (type == "gauche") {
    t_critique <- qt(alpha, ddl)
    p_val <- pt(t_obs, ddl)
    zone_non_rejet <- paste("ZnrH0 <", round(t_critique, 4))
    decision <- ifelse(t_obs < t_critique, "Rejet de H0", "Accepter H0")
    type = "unilatéral a gauche"
    
  } else if (type == "droite") {
    t_critique <- qt(1 - alpha, ddl)
    p_val <- 1 - pt(t_obs, ddl)
    zone_non_rejet <- paste("ZnrH0 >", round(t_critique, 4))
    decision <- ifelse(t_obs > t_critique, "Rejet de H0", "Accepter H0")
    type = "unilatéral a droite"
  }
  
  return(list(
    "type de test" = type,
    "T_observe" = round(t_obs, 4),
    "Valeur_Critique" = round(t_critique, 4),
    "Zone_de_non_Rejet_H0" = zone_non_rejet,
    "P_Value" = round(p_val, 4),
    "Decision" = decision
  ))
}


x <-c(22, 22, 22.01935, 24.47594, 23.2, 24.23325, 23.98385, 28.64754, 16.2, 27.03330, 20.66317, 21.74008,
      22.32433,20.20714, 11.78477)
tt <- test_moyenne_petit_echantillons(donnees = x, mu0 = 20, type = "droite")
print(tt)