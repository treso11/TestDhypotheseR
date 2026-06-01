generer_matrice_correlation <- function(df, methode = "pearson", alpha = 0.05) {
  # 1. Calcul de la matrice des coefficients
  # On ne garde que les colonnes numériques
  df_num <- df[sapply(df, is.numeric)]
  matrice_r <- cor(df_num, method = methode, use = "complete.obs")
  
  # 2. Calcul des p-values (pour tester la significativité)
  n <- ncol(df_num)
  matrice_p <- matrix(NA, n, n)
  colnames(matrice_p) <- rownames(matrice_p) <- colnames(df_num)
  
  for (i in 1:n) {
    for (j in 1:n) {
      if (i == j) {
        matrice_p[i, j] <- 0
      } else {
        test <- cor.test(df_num[[i]], df_num[[j]], method = methode)
        matrice_p[i, j] <- test$p.value
      }
    }
  }
  
  # 3. Retourner une liste propre
  return(list(
    Coefficients = round(matrice_r, 3),
    P_Values = round(matrice_p, 5),
    Significativite = ifelse(matrice_p <= alpha, "*", "")
  ))
}



visualiser_correlation <- function(matrice_r) {
  if (!requireNamespace("corrplot", quietly = TRUE)) {
    install.packages("corrplot")
  }
  library(corrplot)
  
  # On dessine une carte de chaleur (Heatmap)
  corrplot(matrice_r, 
           method = "color", 
           type = "upper", 
           order = "hclust", 
           addCoef.col = "black", # Affiche les coefs
           tl.col = "black",      # Couleur du texte
           diag = FALSE)          # Cache la diagonale (toujours égale à 1)
}