# Application 6 (chapitre 7) : Données réelles : 3 010 salaires
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f)   # fonctions du cours

# --- On ajoute des contrôles ---
card <- read.csv("data/card_1976.csv")
f <- lsalaire ~ educ + exper + I(exper^2) + noir + sud + urbain + urbain66
i <- ~ proche4 + exper + I(exper^2) + noir + sud + urbain + urbain66
mco <- summary(lm(f, data = card))$coefficients["educ", 1:3]
iv  <- dmc(f, i, data = card)$table["educ", ]
round(rbind(mco, iv), 4)
e1 <- lm(update(i, educ ~ .), data = card)      # premiere etape
round(summary(e1)$coefficients["proche4", 3]^2, 1)
