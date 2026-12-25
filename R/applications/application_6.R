# Application 6 (chapitre 7) : Le rendement des études
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
# Lire d'abord le cours PDF de l'application, et faire le calcul à la main. Ce script vient après.
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")   # fonctions du cours

# --- Le calcul à la main ---
card <- read.csv("data/card_1976.csv")
round(aggregate(cbind(noir, sud, urbain, urbain66) ~ proche4, data = card, mean), 2)

# --- L'estimation avec R ---
f  <- lsalaire ~ educ + exper + I(exper^2) + noir + sud + urbain + urbain66
ex <- ~ proche4 + exper + I(exper^2) + noir + sud + urbain + urbain66
etape1 <- lm(update(ex, educ ~ .), data = card)            # z -> études
reduite <- lm(update(ex, lsalaire ~ .), data = card)       # z -> salaire
round(rbind(etudes = summary(etape1)$coefficients["proche4", 1:3],
            salaire = summary(reduite)$coefficients["proche4", 1:3]), 4)

mco <- lm(f, data = card); iv <- dmc(f, ex, data = card)
round(rbind(MCO = summary(mco)$coefficients["educ", 1:3], IV = iv$table["educ", ]), 3)
round(iv$table["educ", "b"] + c(-1, 1) * 1.96 * iv$table["educ", "se"], 3)

# --- Lire ce résultat ---
u <- residuals(etape1)
round(summary(update(mco, . ~ . + u))$coefficients["u", ], 3)

iv2 <- dmc(f, update(ex, ~ . + proche2), data = card)
round(iv2$table["educ", ], 3)
round(sargan(iv2), 3)

# --- Réponse de l'exercice 3 (chercher d'abord seul) ---
nord <- subset(card, sud == 0); f3 <- update(f, . ~ . - sud); ex3 <- update(ex, ~ . - sud)
e3 <- summary(lm(update(ex3, educ ~ .), data = nord))$coefficients["proche4", 3]
round(c(n = nrow(nord), F = e3^2, dmc(f3, ex3, data = nord)$table["educ", ]), 3)
