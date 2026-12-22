# Application 4 (chapitre 5) : Données réelles : 526 salaires
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f)   # fonctions du cours

# --- Pas 2 : l'équation de Mincer ---
sal <- read.csv("data/salaires_1976.csv")
mincer <- lm(log(salaire) ~ femme + educ + exper + I(exper^2)
             + anciennete, data = sal)
round(summary(mincer)$coefficients[, 1:3], 5)
