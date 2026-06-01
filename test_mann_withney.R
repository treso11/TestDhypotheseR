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


test_mann_whitney_cours <- function(g1, g2, alpha = 0.05, type = "bilateral") {
  n1 <- length(g1)
  n2 <- length(g2)
  
  donnees_combinees <- c(g1, g2)
  rangs <- rank(donnees_combinees, ties.method = "average")
  
  W1 <- sum(rangs[1:n1])
  W2 <- sum(rangs[(n1 + 1):(n1 + n2)])
  
  U1 <- W1 - (n1 * (n1 + 1)) / 2
  U2 <- W2 - (n2 * (n2 + 1)) / 2
  
  Uobs <- min(U1, U2)
  
  if (max(n1, n2) >= 20) {
    
    mu_U <- (n1 * n2) / 2
    sigma_U <- sqrt((n1 * n2 * (n1 + n2 + 1)) / 12)
    
    Z_obs <- (U1 - mu_U) / sigma_U
    
    evaluation <- evaluer_decision(
      stat_obs = Z_obs, 
      alpha = alpha, 
      type = type, 
      func_critique = qnorm, 
      func_pval = pnorm
    )
    
    return(c(list(
      Test = "Mann-Whitney",
      U1 = U1, U2 = U2,
      Mu_U = mu_U,
      Sigma_U = round(sigma_U, 4),
      Z_observe = round(Z_obs, 4)
    ), evaluation))
    
  } else {

    if (type == "bilateral") {
      Ucrit <- qwilcox(alpha / 2, n1, n2)
    } else {
      Ucrit <- qwilcox(alpha, n1, n2)
    }
    decision <- ifelse(Uobs < Ucrit, "Rejet de H0", "Accepter H0")
    
    return(list(
      Test = "Mann-Whitney (Méthode Exacte du cours)",
      W1 = W1, 
      W2 = W2,
      U1 = U1, 
      U2 = U2,
      Uobs = Uobs,
      Ucrit = Ucrit,
      Zone_de_non_Rejet_H0 = paste("Uobs <", Ucrit),
      Decision = decision
    ))
  }
}

x1 <- c(2.1,4,6.3,5.4,4.8,3.7,6.1,3.3)
x2 <- c(4.1,0.6,3.1,2.5,4,6.2,1.6,2.2,1.9,5.4)
tt = test_mann_whitney_cours(g1 = x1,g2 = x2 )

print(tt)
