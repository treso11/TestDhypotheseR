analyse_regression_multiple <- function(formule, donnees, alpha = 0.05) {
  # 1. Ajustement du modèle
  modele <- lm(formule, data = donnees)
  sommaire <- summary(modele)
  
  # 2. Statistiques globales
  r_carre <- sommaire$r.squared
  r_carre_ajuste <- sommaire$adj.r.squared
  
  # Test F (Significativité globale du modèle)
  f_stat <- sommaire$fstatistic
  p_val_globale <- pf(f_stat[1], f_stat[2], f_stat[3], lower.tail = FALSE)
  
  # 3. Extraction des coefficients (Tests t individuels)
  coefficients_table <- as.data.frame(sommaire$coefficients)
  colnames(coefficients_table) <- c("Estimation", "Erreur_Std", "T_stat", "P_Value")
  
  # 4. Décision pour chaque variable
  coefficients_table$Significatif <- ifelse(coefficients_table$P_Value <= alpha, "Oui", "Non")
  
  # 5. Retour des résultats
  return(list(
    Modele = deparse(formule),
    R_Carre = round(r_carre, 4),
    R_Carre_Ajuste = round(r_carre_ajuste, 4),
    F_Stat_Global = round(unname(f_stat[1]), 4),
    P_Value_Globale = round(p_val_globale, 6),
    Decision_Globale = ifelse(p_val_globale <= alpha, "Modèle Significatif", "Modèle Non Significatif"),
    Details_Variables = coefficients_table
  ))
}