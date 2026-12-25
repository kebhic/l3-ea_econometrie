# Application 5 (chapitre 6) : Choisir entre quatre modèles de salaire
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
# Lire d'abord le cours PDF de l'application, et faire le calcul à la main. Ce script vient après.
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")   # fonctions du cours

# --- L'estimation avec R ---
w <- read.csv("data/salaires_1976.csv")
f <- list(A = log(salaire) ~ educ,
          B = log(salaire) ~ educ + exper + I(exper^2),
          C = log(salaire) ~ educ + exper + I(exper^2) + anciennete + femme * marie + urbain,
          D = log(salaire) ~ (educ + exper + I(exper^2) + anciennete + femme + marie + urbain)^2)
m <- lapply(f, lm, data = w)
round(t(sapply(m, criteres))[, c("k", "SCR", "R2", "R2aj", "AIC", "BIC")], 3)

cv <- sapply(1:30, function(g) sapply(f, vc_blocs, d = w, graine = g))
round(cbind(moyenne = rowMeans(cv), min = apply(cv, 1, min), max = apply(cv, 1, max)), 3)
c(C_meilleur_que_D = sum(cv["C", ] < cv["D", ]))

# --- Voir le sur-ajustement ---
set.seed(1)
r <- replicate(200, { i <- sample(526, 100)
  sapply(f, function(g) { a <- lm(g, data = w[i, ])
    c(vues = mean(residuals(a)^2), nouvelles = mean((log(w$salaire[-i]) - suppressWarnings(predict(a, w[-i, ])))^2)) }) })
round(apply(r, 1:2, mean), 3)

# --- Se servir du modèle choisi ---
round(summary(m$C)$coefficients[, 1:3], 3)
elle <- data.frame(educ = 16, exper = 5, anciennete = 2, femme = 1, marie = 0, urbain = 1)
round(exp(predict(m$C, elle, interval = "prediction")), 1)

# --- Réponse de l'exercice 3 (chercher d'abord seul) ---
sans <- lm(update(f$C, . ~ . - femme:marie), data = w)
round(rbind(C = criteres(m$C), sans_croisement = criteres(sans))[, c("k", "AIC", "BIC")], 1)
