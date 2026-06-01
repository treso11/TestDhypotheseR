test_ajustement_khi2 <- function(observes, probabilites, alpha = 0.05) {
  
  test_brut <- chisq.test(observes, p = probabilites)
  
  stat_obs <- test_brut$statistic
  df <- test_brut$parameter
  
  
  chi_critique <- qchisq(1 - alpha, df)
  
  return(list(
    Test = "Ajustement du Khi-deux",
    Chi2_observe = round(stat_obs, 4),
    DF = df,
    Valeur_Critique = round(chi_critique, 4),
    P_Value = round(test_brut$p.value, 5),
    Decision = ifelse(stat_obs > chi_critique, "Rejet de H0", "Non-rejet de H0")
  ))
}
observes <- c(10,5,25,20,20)
probabilites <- c(0.2,0.2,0.2,0.2,0.2)
resultat <- test_ajustement_khi2(observes,probabilites)
print(resultat)


