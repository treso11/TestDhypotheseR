source(utils.R)

test_wilcoxon <- function(x1, x2, alpha = 0.05, type = "bilateral") {
  D <- x1 - x2
  
  D <- D[D != 0]
  n <- length(D) 
  
  if (n == 0) stop("Toutes les différences sont nulles.")
  
  test_brut <- wilcox.test(x1, x2, paired = TRUE, exact = FALSE, correct = FALSE)
  w_plus_obs <- test_brut$statistic
  
  if (n >= 30) {
    mu_u <- (n * (n + 1)) / 4
    sigma_u <- sqrt((n * (n + 1) * (2 * n + 1)) / 24)
    
    z_obs <- (w_plus_obs - mu_u) / sigma_u
    
    evaluation <- evaluer_decision(
      stat_obs = z_obs, 
      alpha = alpha, 
      type = type, 
      func_critique = qnorm, 
      func_pval = pnorm
    )
    
    resultat <- c(list(
      Test = paste("Wilcoxon Apparié (Approximation Normale, n =", n, ")"),
      Z_obs = round(z_obs, 4)
    ), evaluation)
    
  } else {
    evaluation <- evaluer_decision(
      stat_obs = w_plus_obs, 
      alpha = alpha, 
      type = type, 
      func_critique = function(p) qsignrank(p, n), 
      func_pval = function(q) psignrank(q, n)
    )
    
    resultat <- c(list(
      Test = paste("Wilcoxon Apparié (Exact, n =", n, ")"),
      W_plus_obs = w_plus_obs
    ), evaluation)
  }
  
  return(resultat)
}


x <- c(52,55,48,50,54,53,49,51)
result <- test_wilcoxon(x, mu0 = 50)
print(result)