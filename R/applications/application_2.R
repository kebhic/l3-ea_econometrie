# Application 2 (chapitre 3) : Données réelles : 175 pays
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f)   # fonctions du cours

# --- L'estimation ---
monde <- read.csv("data/pays_2019.csv")
libre <- lm(log(pib) ~ log(emploi) + log(capital), data = monde)
round(summary(libre)$coefficients, 3)
sum(coef(libre)[2:3])      # alpha + beta
