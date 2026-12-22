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
