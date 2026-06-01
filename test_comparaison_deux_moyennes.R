source(utils.R)

test_2_moyennes_cours <- function(g1, g2, mu_diff = 0, 
                                  sigma1_sq = NULL, sigma2_sq = NULL, 
                                  var_egales = FALSE, 
                                  alpha = 0.05, type = "bilateral") {
  
  n1 <- length(g1)
  n2 <- length(g2)
  x_bar1 <- mean(g1)
  x_bar2 <- mean(g2)
  s1_sq <- var(g1) 
  s2_sq <- var(g2)
  
  distribution <- "" 
  stat_obs <- 0
  ddl <- NA
  methode <- ""
  
  #Grands échantillons OU Variances de pop connues
  if ((n1 >= 30 && n2 >= 30) || (!is.null(sigma1_sq) && !is.null(sigma2_sq))) {
    distribution <- "Z"
    
    if (!is.null(sigma1_sq) && !is.null(sigma2_sq)) {
      methode <- "Test Z (Variances population connues)"
      erreur_standard <- sqrt((sigma1_sq / n1) + (sigma2_sq / n2))
      
    } else {
      methode <- "Test Z (Grands échantillons n >= 30)"
      erreur_standard <- sqrt((s1_sq / n1) + (s2_sq / n2))
    }
    
    stat_obs <- ((x_bar1 - x_bar2) - mu_diff) / erreur_standard
    
    #Petits échantillons (n < 30)
  } else {
    distribution <- "T"
    
    if (var_egales == TRUE) {
      methode <- "Test T (Petits échantillons, Variances égales)"
      ddl <- n1 + n2 - 2
      
      sp <- sqrt(((n1 - 1) * s1_sq + (n2 - 1) * s2_sq) / (n1 + n2 - 2))
      erreur_standard <- sp * sqrt((1 / n1) + (1 / n2))
      
    } else {
      methode <- "Test T (Petits échantillons, Variances différentes)"
      erreur_standard <- sqrt((s1_sq / n1) + (s2_sq / n2))
      
      # Calcul  du ddl 
      num_ddl <- (s1_sq/n1 + s2_sq/n2)^2
      den_ddl <- ((1/(n1-1)) * (s1_sq/n1)^2) + ((1/(n2-1)) * (s2_sq/n2)^2)
      ddl <- num_ddl / den_ddl
    }
    
    stat_obs <- ((x_bar1 - x_bar2) - mu_diff) / erreur_standard
  }
  
 
  
  
  
  
  get_critique <- function(p) {
    if (distribution == "Z") return(qnorm(p)) else return(qt(p, df = ddl))
  }
  get_pval <- function(q) {
    if (distribution == "Z") return(pnorm(q)) else return(pt(q, df = ddl))
  }
  
  if (type == "bilateral") {
    val_critique <- get_critique(1 - alpha/2)
    p_val <- 2 * (1 - get_pval(abs(stat_obs)))
    zone_rejet <- paste("Stat <", round(-val_critique, 3), "ou Stat >", round(val_critique, 3))
    decision <- ifelse(abs(stat_obs) > val_critique, "Rejet de H0", "Non-rejet de H0")
    
  } else if (type == "gauche") {
    val_critique <- get_critique(alpha)
    p_val <- get_pval(stat_obs)
    zone_rejet <- paste("Stat <", round(val_critique, 3))
    decision <- ifelse(stat_obs < val_critique, "Rejet de H0", "Non-rejet de H0")
    
  } else if (type == "droite") {
    val_critique <- get_critique(1 - alpha)
    p_val <- 1 - get_pval(stat_obs)
    zone_rejet <- paste("Stat >", round(val_critique, 3))
    decision <- ifelse(stat_obs > val_critique, "Rejet de H0", "Non-rejet de H0")
  }
  
  resultats <- list(
    Methode_Utilisee = methode,
    Statistique_Obs = round(stat_obs, 4),
    Valeur_Critique = round(val_critique, 4),
    Zone_de_Rejet = zone_rejet,
    P_Value = round(p_val, 5),
    Decision = decision
  )
  
  if (distribution == "T") {
    resultats$Degres_Liberte <- round(ddl, 2)
  }
  
  return(resultats)
}
