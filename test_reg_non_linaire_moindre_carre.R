analyse_regression_non_lineaire <- function(formule, donnees, departs, alpha = 0.05) {
  
  # 1. Ajustement du modèle par itérations
  # On utilise tryCatch car nls peut échouer si les 'departs' sont mauvais
  modele <- tryCatch({
    nls(formule, data = donnees, start = departs)
  }, error = function(e) {
    return(paste("Erreur de convergence :", e$message))
  })
  
  if (is.character(modele)) return(modele)
  
  sommaire <- summary(modele)
  
  # 2. Extraction des coefficients (Tests t)
  coefficients_table <- as.data.frame(sommaire$coefficients)
  colnames(coefficients_table) <- c("Estimation", "Erreur_Std", "T_stat", "P_Value")
  coefficients_table$Significatif <- ifelse(coefficients_table$P_Value <= alpha, "Oui", "Non")
  
  # 3. Qualité du fit (Residual Standard Error)
  # Le R-carré n'est mathématiquement pas défini pour le non-linéaire
  sigma_res <- sommaire$sigma
  
  return(list(
    Test = "Régression Non Linéaire (nls)",
    Formule = deparse(formule),
    Erreur_Standard_Residuelle = round(sigma_res, 4),
    Details_Parametres = coefficients_table,
    Convergence = "Réussie"
  ))
}