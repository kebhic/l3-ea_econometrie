# Application 7 (chapitre 8) : Un petit modèle de Keynes pour l'Algérie
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
# Lire d'abord le cours PDF de l'application, et faire le calcul à la main. Ce script vient après.
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")   # fonctions du cours

# --- L'estimation avec R ---
dz <- read.csv("data/algerie_1960_2019.csv"); dz$A <- dz$pib - dz$conso
z <- subset(dz, annee >= 2012)
mco <- lm(conso ~ pib, data = z); iv <- dmc(conso ~ pib, ~ A, data = z)
b <- c(MCO = coef(mco)[["pib"]], instrument = iv$table["pib", "b"])
round(rbind(beta2 = b, multiplicateur = 1 / (1 - b)), 3)

reduite <- lm(pib ~ A, data = z)
round(summary(reduite)$coefficients["A", 1:3], 3)
round(confint(reduite)["A", ], 1)

# --- Le résultat est-il solide ? ---
calcul <- function(debut, fin) {
  z <- subset(dz, annee >= debut & annee <= fin)
  b <- dmc(conso ~ pib, ~ A, data = z)$table["pib", "b"]
  c(beta2 = b, multiplicateur = 1 / (1 - b),
    F = summary(lm(pib ~ A, data = z))$fstatistic[[1]])
}
round(rbind("1990-2000" = calcul(1990, 2000), "2000-2008" = calcul(2000, 2008),
            "2008-2019" = calcul(2008, 2019), "2012-2019" = calcul(2012, 2019)), 2)

# --- Réponse de l'exercice 3 (chercher d'abord seul) ---
v <- data.frame(annee = dz$annee[-1], dC = diff(dz$conso),
                dY = diff(dz$pib), dA = diff(dz$A))
v <- subset(v, annee >= 1970)
round(c(MCO = coef(lm(dC ~ dY, data = v))[["dY"]],
        dmc(dC ~ dY, ~ dA, data = v)$table["dY", ]), 2)
