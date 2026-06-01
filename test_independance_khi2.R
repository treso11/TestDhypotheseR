test_independance_khi2 <- function(table_contingence, alpha = 0.05) {
  # Calcul via la fonction native
  test_brut <- chisq.test(table_contingence)
  
  stat_obs <- test_brut$statistic
  df <- test_brut$parameter
  
  # Point critique
  chi_critique <- qchisq(1 - alpha, df)
  
  return(list(
    Test = "Indépendance/Homogénéité du Khi-deux",
    Chi2_observe = round(stat_obs, 4),
    DF = df,
    Valeur_Critique = round(chi_critique, 4),
    P_Value = round(test_brut$p.value, 5),
    Decision = ifelse(stat_obs > chi_critique, "Rejet de H0", "Non-rejet de H0")
  ))
}
table_contingence <- matrix(c(50,5,10,20,30,10), nrow = 2)
dimnames(table_contingence) <- list(row = c("hommes","femmes"),
                                    col = c("oui","non","neutre"))
resultat <- test_independance_khi2(table_contingence)
print(resultat)

