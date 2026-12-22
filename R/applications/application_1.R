# Application 1 (chapitre 2) : Données réelles : 175 pays
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f)   # fonctions du cours

# --- L'estimation ---
monde <- read.csv("data/pays_2019.csv")
m <- lm(conso_hab ~ pib_hab, data = monde)
round(summary(m)$coefficients, 3)
round(c(R2 = summary(m)$r.squared, sigma = sigma(m)), 3)
