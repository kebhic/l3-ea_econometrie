# =====================================================================
#  R/fonctions_mco.R -- la régression en R de base (aucun package)
#  Le même fichier pour la série, les diaporamas et le travail personnel.
# =====================================================================

# Moindres carrés par les matrices : b = (X'X)^-1 X'y
mco_base <- function(y, x) {
  X <- cbind(constante = 1, x = x)          # colonne de 1, puis x
  n <- nrow(X); k <- ncol(X)
  XtX1 <- solve(t(X) %*% X)                 # (X'X)^-1
  b <- drop(XtX1 %*% t(X) %*% y)            # coefficients
  aj <- drop(X %*% b); e <- y - aj          # valeurs ajustees, residus
  SCR <- sum(e^2); SCT <- sum((y - mean(y))^2)
  s2 <- SCR / (n - k)                       # variance estimee
  V <- s2 * XtX1; se <- sqrt(diag(V))       # covariances, erreurs-types
  list(X = X, y = y, b = b, ajuste = aj, residus = e, n = n, k = k,
       SCT = SCT, SCE = SCT - SCR, SCR = SCR, R2 = 1 - SCR / SCT,
       s2 = s2, s = sqrt(s2), V = V, se = se, t = b / se,
       p = 2 * pt(-abs(b / se), n - k))
}

# Prevision en x0 : moyenne (IC) et valeur individuelle (IP)
prevoir <- function(m, x0, niveau = 0.95) {
  v <- c(1, x0)
  y0 <- sum(v * m$b)
  h0 <- drop(t(v) %*% solve(t(m$X) %*% m$X) %*% v)   # terme de distance
  q <- qt(1 - (1 - niveau) / 2, m$n - m$k)
  rbind(moyenne    = c(prev = y0, bas = y0 - q * m$s * sqrt(h0),
                       haut = y0 + q * m$s * sqrt(h0)),
        individuel = c(y0, y0 - q * m$s * sqrt(1 + h0),
                       y0 + q * m$s * sqrt(1 + h0)))
}

# Nuage, droite des moindres carres, residus en tirets
nuage_droite <- function(m, noms = NULL, xlab = "x", ylab = "y",
                         droite = TRUE, residus = TRUE, cote = 4, ...) {
  x <- m$X[, 2]
  plot(x, m$y, type = "n", xlab = xlab, ylab = ylab, bty = "l", ...)
  if (residus) segments(x, m$y, x, m$ajuste, col = pal$re, lty = 2, lwd = 1.8)
  if (droite) abline(m$b, col = pal$dr, lwd = 2.5)
  points(x, m$y, pch = 19, col = pal$pt, cex = 1.4)
  if (!is.null(noms)) text(x, m$y, noms, pos = cote, col = pal$txt, cex = 0.85)
}

# Droite et bandes : confiance (moyenne) et prevision (individu)
bandes <- function(m, xlab = "x", ylab = "y", ...) {
  x <- m$X[, 2]; g <- seq(min(x), max(x), length.out = 80)
  L <- lapply(g, function(z) prevoir(m, z))
  B <- t(vapply(L, function(r) c(r[1, ], r[2, 2:3]), numeric(5)))
  plot(x, m$y, type = "n", ylim = range(B), xlab = xlab, ylab = ylab, bty = "l", ...)
  polygon(c(g, rev(g)), c(B[, 4], rev(B[, 5])), border = NA, col = grDevices::adjustcolor(pal$dr, 0.15))
  polygon(c(g, rev(g)), c(B[, 2], rev(B[, 3])), border = NA, col = grDevices::adjustcolor(pal$dr, 0.40))
  lines(g, B[, 1], col = pal$dr, lwd = 2.5)
  points(x, m$y, pch = 19, col = pal$pt, cex = 1.3)
}
