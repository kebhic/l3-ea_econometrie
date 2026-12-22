# =====================================================================
#  R/fonctions_iv.R -- variables instrumentales (chapitre 7), R de base
#  dmc() : doubles moindres carres. f a deux parties :
#     f   = modele,       par exemple  y ~ x + w
#     ins = exogenes,     par exemple    ~ z + w
#  Resultat : $table (coefficients), $residus, $Z
# =====================================================================
dmc <- function(f, ins, data) {
  mf <- model.frame(f, data); y <- model.response(mf)
  X <- model.matrix(f, data); Z <- model.matrix(ins, data)
  Xc <- Z %*% solve(t(Z) %*% Z, t(Z) %*% X)     # etape 1 : X ajuste
  A  <- solve(t(Xc) %*% Xc)
  b  <- drop(A %*% t(Xc) %*% y)                 # etape 2 : coefficients
  e  <- drop(y - X %*% b)                       # residus avec le VRAI X
  s2 <- sum(e^2) / (nrow(X) - ncol(X))
  se <- sqrt(s2 * diag(A))
  list(table = cbind(b = b, se = se, t = b / se), residus = e, Z = Z)
}

# Test de Sargan : n R2 des residus sur tous les exogenes
sargan <- function(m) {
  e <- m$residus; Z <- m$Z; ddl <- ncol(Z) - nrow(m$table)
  J <- length(e) * summary(lm(e ~ Z[, -1]))$r.squared
  c(J = J, ddl = ddl, p = pchisq(J, ddl, lower.tail = FALSE))
}
