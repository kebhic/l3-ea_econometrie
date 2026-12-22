# =====================================================================
#  R/fonctions_avance.R -- économétrie avancée (FACULTATIF), R de base
# =====================================================================

# Réponses d'un VAR(1) à un choc : puissances de la matrice A
reponses <- function(A, choc, h = 6) {
  R <- matrix(choc, 1); for (s in seq_len(h)) R <- rbind(R, c(A %*% R[s, ]))
  dimnames(R) <- list(0:h, rownames(A)); R
}

# GARCH(1,1) par maximum de vraisemblance : s2 = w + a e(-1)^2 + b s2(-1)
garch11 <- function(r) {
  v <- function(p) {                      # p est transformé : a, b >= 0 et a + b < 1
    w <- exp(p[1]); a <- 0.999 * plogis(p[2]); b <- (0.999 - a) * plogis(p[3])
    e <- r - p[4]; s <- numeric(length(e)); s[1] <- var(r)
    for (t in 2:length(e)) s[t] <- w + a * e[t - 1]^2 + b * s[t - 1]
    list(w = w, a = a, b = b, m = p[4], s2 = s, moins_l = 0.5 * sum(log(s) + e^2 / s))
  }
  f <- function(p) v(p)$moins_l
  o <- optim(c(log(var(r) / 3), -1, 0, mean(r)), f, control = list(maxit = 5000))
  o <- optim(o$par, f, method = "BFGS"); v(o$par)
}

# Panel : MCO, inter, effets fixes (intra), effets aléatoires, test de Hausman
# y : vecteur ; X : variables explicatives (data.frame ou matrice) ; id : les unités
panel_base <- function(y, X, id) {
  X <- as.matrix(X); id <- as.character(id); k <- ncol(X); n <- length(y); N <- length(unique(id))
  Ti <- c(table(id)[id]); stopifnot(length(unique(Ti)) == 1); Te <- Ti[[1]]      # panel complet
  moy <- function(v) ave(v, id); Xm <- apply(X, 2, moy); ym <- moy(y)
  Xw <- X - Xm; yw <- y - ym; W <- solve(crossprod(Xw)); bw <- c(W %*% crossprod(Xw, yw))
  ew <- c(yw - Xw %*% bw); s2e <- sum(ew^2) / (n - N - k)
  u <- !duplicated(id); mb <- lm(ym[u] ~ Xm[u, ]); s21 <- Te * sum(residuals(mb)^2) / (N - k - 1)
  theta <- max(0, 1 - sqrt(s2e / s21))
  Z <- cbind(1 - theta, X - theta * Xm); G <- solve(crossprod(Z)); br <- c(G %*% crossprod(Z, y - theta * ym))[-1]
  Vw <- s2e * W; Vr <- s2e * G[-1, -1, drop = FALSE]; d <- bw - br
  S <- rowsum(Xw * ew, id); Vc <- W %*% crossprod(S) %*% W * N / (N - 1)           # groupé par unité
  H <- c(t(d) %*% solve(Vw - Vr) %*% d)
  tab <- cbind(MCO = coef(lm(y ~ X))[-1], inter = coef(mb)[-1], fixes = bw, et_fixes = sqrt(diag(Vw)), et_groupe = sqrt(diag(Vc)),
               aleatoires = br, et_aleat = sqrt(diag(Vr))); rownames(tab) <- colnames(X)
  list(table = tab, s2e = s2e, s21 = s21, theta = theta, hausman = c(H = H, ddl = k, p = pchisq(H, k, lower.tail = FALSE)), residus = ew)
}

# Effets fixes « pays » et « année » : on retire les deux moyennes (panel complet)
deux_dimensions <- function(y, x, id, temps) {
  f <- function(v) v - ave(v, id) - ave(v, temps) + mean(v)
  Y <- f(y); X <- f(x); b <- sum(X * Y) / sum(X^2); e <- Y - b * X; N <- length(unique(id))
  c(b = b, et_groupe = sqrt(sum(tapply(X * e, id, sum)^2) * N / (N - 1)) / sum(X^2))
}

# Panel dynamique simulé : y = a_i + rho y(-1) + e ; MCO, effets fixes, instrument y(-2)
panel_dynamique <- function(Te, N = 200, rho = 0.5) {
  a <- rnorm(N); Y <- matrix(a / (1 - rho), N, Te + 51)
  for (t in 2:(Te + 51)) Y[, t] <- a + rho * Y[, t - 1] + rnorm(N)
  Y <- Y[, 51:(Te + 51)]; y <- Y[, -1]; l <- Y[, -(Te + 1)]                       # y et y(-1)
  yw <- y - rowMeans(y); lw <- l - rowMeans(l); z <- Y[, 1:(Te - 1)]
  dy <- Y[, 3:(Te + 1)] - Y[, 2:Te]; dl <- Y[, 2:Te] - z
  c(MCO = cov(c(l), c(y)) / var(c(l)), fixes = sum(lw * yw) / sum(lw^2), instrument = sum(z * dy) / sum(z * dl))
}

# Écart standardisé entre traités et témoins (w : poids des témoins)
ecart_std <- function(x, d, w = rep(1, length(x)))
  (mean(x[d == 1]) - weighted.mean(x[d == 0], w[d == 0])) / sd(x[d == 1])

# Appariement : le témoin au score le plus proche, avec remise ; effet sur les traités
apparier <- function(y, d, score) {
  i1 <- which(d == 1); i0 <- which(d == 0)
  j <- i0[sapply(score[i1], function(s) which.min(abs(score[i0] - s)))]
  list(effet = mean(y[i1] - y[j]), temoins = j, poids = tabulate(j, length(y)))
}

# Pondération : un témoin compte p / (1 - p) ; effet sur les traités
ponderer <- function(y, d, score) {
  w <- ifelse(d == 1, 1, score / (1 - score))
  c(effet = mean(y[d == 1]) - weighted.mean(y[d == 0], w[d == 0]))
}

# Discontinuité : une droite de chaque côté du seuil, dans une fenêtre h
saut <- function(y, x, seuil = 0, h = Inf) {
  k <- abs(x - seuil) <= h; z <- x[k] - seuil; D <- as.numeric(z >= 0)
  s <- summary(lm(y[k] ~ D * z))$coefficients["D", ]; c(saut = s[[1]], et = s[[2]], n = sum(k))
}
