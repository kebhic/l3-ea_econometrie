# =====================================================================
#  R/fonctions_st.R -- series temporelles (chapitre 9), R de base
# =====================================================================

# Durbin-Watson : proche de 2 si les residus ne sont pas lies
dw <- function(m) { e <- residuals(m); sum(diff(e)^2) / sum(e^2) }

# Breusch-Godfrey a l'ordre p : LM = n R2 (e sur les x et p retards de e)
bg <- function(m, p = 1) {
  e <- residuals(m); X <- model.matrix(m); n <- length(e)
  R <- sapply(1:p, function(j) c(rep(0, j), e[1:(n - j)]))
  LM <- n * summary(lm(e ~ X[, -1] + R))$r.squared
  c(LM = LM, ddl = p, p = pchisq(LM, p, lower.tail = FALSE))
}

# Dickey-Fuller augmente : p retards, avec ou sans tendance
adf <- function(y, p = 0, tendance = FALSE) {
  dy <- diff(y); n <- length(dy); i <- (p + 1):n
  D <- data.frame(dy = dy[i], y1 = y[i])        # y1 = niveau precedent
  for (j in seq_len(p)) D[[paste0("d", j)]] <- dy[i - j]
  if (tendance) D$t <- i
  s <- summary(lm(dy ~ ., data = D))$coefficients["y1", ]
  c(gamma = s[[1]], tau = s[[3]], critique = if (tendance) -3.41 else -2.86)
}
