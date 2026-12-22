# =====================================================================
#  R/fonctions_select.R -- comparer des modèles (chapitre 6), R de base
#  Chaque fonction reçoit un modèle estimé par lm().
# =====================================================================

# Erreur de prevision "un contre tous" : une seule estimation suffit
loocv <- function(m) mean((residuals(m) / (1 - hatvalues(m)))^2)

# Les criteres du cours, calcules avec la somme des carres des residus
criteres <- function(m) {
  n <- nobs(m); k <- length(coef(m)); SCR <- deviance(m)
  a <- n * log(SCR / n)
  c(k = k, SCR = SCR, R2 = summary(m)$r.squared,
    R2aj = summary(m)$adj.r.squared, AIC = a + 2 * k,
    BIC = a + k * log(n), LOOCV = loocv(m))
}

# Un tableau : une ligne par modele
comparer <- function(...) t(sapply(list(...), criteres))

# Validation croisee en K blocs, pour une formule et un tableau
vc_blocs <- function(f, d, K = 10, graine = 2026) {
  set.seed(graine); bloc <- sample(rep(1:K, length.out = nrow(d)))
  err <- lapply(1:K, function(b) {
    m <- lm(f, data = d[bloc != b, ])       # on estime sans le bloc b
    y <- model.response(model.frame(f, d[bloc == b, ]))
    (y - predict(m, d[bloc == b, ]))^2      # on prevoit le bloc b
  })
  mean(unlist(err))
}
