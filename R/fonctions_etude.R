# =====================================================================
#  R/fonctions_etude.R -- conduire une etude (chapitre 10), R de base
# =====================================================================

# Tableau de plusieurs modeles : coefficient, erreur-type robuste, n et R2
tableau <- function(var, ...) {
  t(sapply(list(...), function(m)
    c(coef = coef(m)[[var]], se = se_robuste(m)[[var]],
      n = nobs(m), R2 = summary(m)$r.squared)))
}

# Effets fixes : on retire a chaque unite sa moyenne (une seule variable x)
effets_fixes <- function(y, x, id) {
  dy <- y - ave(y, id); dx <- x - ave(x, id)    # ecarts a la moyenne de l'unite
  b  <- sum(dx * dy) / sum(dx^2)
  ddl <- length(y) - length(unique(id)) - 1     # on a aussi estime les moyennes
  se <- sqrt(sum((dy - b * dx)^2) / ddl / sum(dx^2))
  c(pente = b, se = se, t = b / se, ddl = ddl)
}

# Cointegration (Engle-Granger) : racine unitaire sur les residus, sans constante
coint <- function(y, x, p = 1) {
  e <- residuals(lm(y ~ x)); de <- diff(e); n <- length(de); i <- (p + 1):n
  D <- data.frame(de = de[i], e1 = e[i])
  for (j in seq_len(p)) D[[paste0("d", j)]] <- de[i - j]
  c(tau = summary(lm(de ~ 0 + ., data = D))$coefficients["e1", 3], critique = -3.34)
}

# Regression ridge : lambda = 0 redonne les moindres carres (variables centrees)
ridge <- function(y, X, lambda) {
  X <- scale(as.matrix(X), scale = FALSE); y <- y - mean(y)
  drop(solve(t(X) %*% X + lambda * diag(ncol(X)), t(X) %*% y))
}
