test_variance <- function(x, y, alpha = 0.05, alter = "bilaterale") {
  
  #  Tailles et variances 
  n1   <- length(x)
  n2   <- length(y)
  var1 <- var(x)
  var2 <- var(y)
  
  #  F_obs : max / min  
  var_grande  <- max(var1, var2)       
  var_petite  <- min(var1, var2)       
  
  F_obs <- var_grande / var_petite     
  
  # DDL associés : on suit quelle variance est où
  if (var1 >= var2) {
    ddl1 <- n1 - 1 
    ddl2 <- n2 - 1
  } else {
    ddl2 <- n2 - 1   
    ddl1 <- n1 - 1   
  }
  
  # Valeurs critiques et p-valeur 
  alter <- tolower(alter)
  
  if (alter == "bilaterale") {
    F_crit_low  <- qf(alpha / 2,       ddl1, ddl2)
    F_crit_high <- qf(1 - alpha / 2,   ddl1, ddl2)
    p_value     <- 2 * (1 - pf(F_obs,  ddl1, ddl2))
    
  } else if (alter == "superieure") {
    F_crit_low  <- 0
    F_crit_high <- qf(1 - alpha,       ddl1, ddl2)
    p_value     <- 1 - pf(F_obs,       ddl1, ddl2)
    
  } else if (alter == "inferieure") {
    F_crit_low  <- qf(alpha,           ddl1, ddl2)
    F_crit_high <- Inf
    p_value     <- pf(F_obs,           ddl1, ddl2)
    
  } else {
    stop("alter doit être 'bilaterale', 'superieure' ou 'inferieure'")
  }
  
  #  Décision
  if (alter == "bilaterale") {
    decision <- ifelse(F_obs > F_crit_high | F_obs < F_crit_low,
                       "Rejet de H0 : variances significativement différentes",
                       "Non-rejet de H0 : variances non significativement différentes")
  } else if (alter == "superieure") {
    decision <- ifelse(F_obs > F_crit_high,
                       "Rejet de H0 : σ_grande > σ_petite significatif",
                       "Non-rejet de H0")
  } else {
    decision <- ifelse(F_obs < F_crit_low,
                       "Rejet de H0 : σ_grande < σ_petite significatif",
                       "Non-rejet de H0")
  }
  
  # Courbe de densité F 
  x_max  <- max(F_crit_high * 1.6, F_obs * 1.4, 5)
  x_vals <- seq(0.001, x_max, length.out = 500)
  y_vals <- df(x_vals, ddl1, ddl2)
  
# Tracé de base
  plot(x_vals, y_vals,
       type = "l", lwd = 2, col = "#2c3e50",
       main = paste0("Test de Fisher — Comparaison des variances\n",
                     "Var_grande=", round(var_grande, 3),
                     "  |  Var_petite=", round(var_petite, 3),
                     "  |  α=", alpha),
       xlab = "Valeur de F",
       ylab = "Densité",
       ylim = c(0, max(y_vals) * 1.15),
       las  = 1)
  
  #  Zones colorées
  
  # Zone rejet DROITE
  if (is.finite(F_crit_high)) {
    x_rd <- c(F_crit_high, x_vals[x_vals >= F_crit_high], max(x_vals))
    y_rd <- c(0, df(x_vals[x_vals >= F_crit_high], ddl1, ddl2), 0)
    polygon(x_rd, y_rd, col = rgb(0.9, 0.2, 0.2, 0.4), border = NA)
  }
  
  # Zone rejet GAUCHE
  if (F_crit_low > 0) {
    x_rg <- c(0, x_vals[x_vals <= F_crit_low], F_crit_low)
    y_rg <- c(0, df(x_vals[x_vals <= F_crit_low], ddl1, ddl2), 0)
    polygon(x_rg, y_rg, col = rgb(0.9, 0.2, 0.2, 0.4), border = NA)
  }
  
  # Zone non-rejet VERTE
  lo   <- max(F_crit_low, 0.001)
  hi   <- min(F_crit_high, max(x_vals))
  x_nr <- c(lo, x_vals[x_vals >= lo & x_vals <= hi], hi)
  y_nr <- c(0,  df(x_vals[x_vals >= lo & x_vals <= hi], ddl1, ddl2), 0)
  polygon(x_nr, y_nr, col = rgb(0.1, 0.75, 0.3, 0.20), border = NA)
  
  # Redessiner la courbe par-dessus
  lines(x_vals, y_vals, lwd = 2, col = "#2c3e50")
  
  #  Lignes verticales 
  if (is.finite(F_crit_high))
    abline(v = F_crit_high, lty = 2, lwd = 1.8, col = "#c0392b")
  if (F_crit_low > 0)
    abline(v = F_crit_low,  lty = 2, lwd = 1.8, col = "#c0392b")
  
  couleur_obs <- ifelse(grepl("Rejet de H0", decision), "#e74c3c", "#27ae60")
  abline(v = F_obs, lty = 1, lwd = 2.2, col = couleur_obs)
  
# Annotations
  y_top <- max(y_vals) * 1.05
  if (is.finite(F_crit_high))
    text(F_crit_high, y_top,
         labels = paste0("Fc=", round(F_crit_high, 3)),
         col = "#c0392b", cex = 0.85, adj = c(-0.1, 0.5))
  text(F_obs, y_top * 0.88,
       labels = paste0("Fo=", round(F_obs, 3)),
       col = couleur_obs, cex = 0.85, adj = c(-0.1, 0.5))
  
  #  Légende
  legend("topright",
         legend = c("Densité F", "F observée", "F critique(s)",
                    "Zone de rejet", "Zone de non-rejet"),
         lty = c(1, 1, 2, NA, NA),
         lwd = c(2, 2, 1.8, NA, NA),
         pch = c(NA, NA, NA, 15, 15),
         col = c("#2c3e50", couleur_obs, "#c0392b",
                 rgb(0.9, 0.2, 0.2, 0.7),
                 rgb(0.1, 0.75, 0.3, 0.5)),
         bty = "n", cex = 0.85)
  
# Résultats console
  cat("\n")
  cat("   TEST F DE FISHER — DEUX VARIANCES\n")
  cat("\n")
  cat(sprintf("  Var grande  = %.5f  (ddl = %d)\n", var_grande, ddl1))
  cat(sprintf("  Var petite  = %.5f  (ddl = %d)\n", var_petite, ddl2))
  cat(sprintf("  F_obs = max/min = %.3f / %.3f = %.5f\n",
              var_grande, var_petite, F_obs))
  if (is.finite(F_crit_high))
    cat(sprintf("  F critique  = %.5f\n", F_crit_high))
  cat(sprintf("  p-valeur    = %.5f\n", p_value))
  cat(sprintf("  Seuil α     = %.2f\n", alpha))
  cat(sprintf("  Alternative : %s\n", alter))
  cat("\n")
  cat(sprintf("  → %s\n", decision))
  cat("\n")
  
  # ── 12. Retour ────────────────────────────────────────────────
  invisible(list(
    var_grande  = var_grande,
    var_petite  = var_petite,
    F_observee  = F_obs,
    F_critique  = F_crit_high,
    ddl         = c(ddl1, ddl2),
    p_value     = p_value,
    decision    = decision
  ))
}

#  Exemple
set.seed(42)
x <- rnorm(30, mean = 50, sd = 5)
y <- rnorm(40, mean = 50, sd = 8)

test_variance(x, y, alpha = 0.05, alter = "bilaterale")
