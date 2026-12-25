# Application 4 (chapitre 5) : L'écart de salaire entre femmes et hommes
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
# Lire d'abord le cours PDF de l'application, et faire le calcul à la main. Ce script vient après.
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")   # fonctions du cours

# --- L'estimation avec R ---
sal <- read.csv("data/salaires_1976.csv")
brut <- lm(log(salaire) ~ femme, data = sal)
mincer <- lm(log(salaire) ~ femme + educ + exper + I(exper^2) + anciennete, data = sal)
round(cbind(coef = coef(mincer), robuste = se_robuste(mincer), t = coef(mincer) / se_robuste(mincer)), 4)
round(100 * (exp(c(brut = coef(brut)[["femme"]], a_egalite = coef(mincer)[["femme"]])) - 1), 1)

X <- model.matrix(~ educ + exper + I(exper^2) + anciennete, sal); h <- sal$femme == 0; lw <- log(sal$salaire)
bh <- lm.fit(X[h, ], lw[h])$coefficients; bf <- lm.fit(X[!h, ], lw[!h])$coefficients
d <- colMeans(X[h, ]) - colMeans(X[!h, ])
round(c(total = mean(lw[h]) - mean(lw[!h]), expliquee = sum(d * bh),
        non_expliquee = sum(colMeans(X[!h, ]) * (bh - bf)), autre_choix = sum(d * bf)), 3)

# --- Vérifier, et regarder de plus près ---
round(c(BP = bp_base(mincer)[["p"]], RESET = reset_base(mincer)[["p"]]), 3)
etudes <- update(mincer, . ~ . + femme:educ)       # les études sont-elles moins payées ?
round(summary(etudes)$coefficients["femme:educ", ], 3)
couple <- update(mincer, . ~ . + marie + femme:marie)
round(summary(couple)$coefficients[c("femme", "marie", "femme:marie"), ], 3)

# --- Réponse de l'exercice 3 (chercher d'abord seul) ---
b <- coef(mincer); round(-b[["exper"]] / (2 * b[["I(exper^2)"]]), 1)
