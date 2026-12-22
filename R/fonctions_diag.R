# =====================================================================
#  R/fonctions_diag.R -- les diagnostics du chapitre 4, en R de base
#  Chaque fonction reçoit un modèle estimé par lm().
# =====================================================================

# Facteurs d'inflation de la variance : 1 / (1 - R2 auxiliaire)
vif_base <- function(m) {
  X <- model.matrix(m)[, -1, drop = FALSE]
  sapply(colnames(X), function(j) {
    a <- lm(X[, j] ~ X[, colnames(X) != j])
    1 / (1 - summary(a)$r.squared)
  })
}

# Breusch-Pagan (version de Koenker) : LM = n * R2 de e^2 sur les x
bp_base <- function(m) {
  X <- model.matrix(m); e2 <- residuals(m)^2
  LM <- length(e2) * summary(lm(e2 ~ X[, -1]))$r.squared
  c(LM = LM, ddl = ncol(X) - 1, p = pchisq(LM, ncol(X) - 1, lower.tail = FALSE))
}

# Erreurs-types robustes de White : HC0, HC1 ou HC3
se_robuste <- function(m, type = "HC3") {
  X <- model.matrix(m); e <- residuals(m); n <- nrow(X); k <- ncol(X)
  w <- switch(type, HC0 = e^2, HC1 = e^2 * n / (n - k),
              HC3 = e^2 / (1 - hatvalues(m))^2)
  A <- solve(t(X) %*% X)
  sqrt(diag(A %*% t(X) %*% (w * X) %*% A))  # le "sandwich"
}

# Jarque-Bera : asymetrie S et aplatissement K des residus
jb_base <- function(m) {
  e <- residuals(m); m2 <- mean(e^2)
  S <- mean(e^3) / m2^1.5; K <- mean(e^4) / m2^2
  JB <- df.residual(m) / 6 * (S^2 + (K - 3)^2 / 4)
  c(S = S, K = K, JB = JB, p = pchisq(JB, 2, lower.tail = FALSE))
}

# RESET : ajouter les puissances 2 et 3 des valeurs ajustees, puis test F
reset_base <- function(m) {
  y <- model.response(model.frame(m)); X <- model.matrix(m); a <- fitted(m)
  a <- as.numeric(scale(a))                 # meme test, calcul plus stable
  g <- lm(y ~ X[, -1] + I(a^2) + I(a^3))
  F <- ((deviance(m) - deviance(g)) / 2) / (deviance(g) / df.residual(g))
  c(F = F, ddl1 = 2, ddl2 = df.residual(g),
    p = pf(F, 2, df.residual(g), lower.tail = FALSE))
}
