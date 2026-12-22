# Application 7 (chapitre 8) : L'Algérie, 2012–2019
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f)   # fonctions du cours

# --- Vérifier avec R ---
dz <- read.csv("data/algerie_1960_2019.csv")
dz$A <- dz$pib - dz$conso
z <- dz[dz$annee >= 2012, ]
b <- c(MCO = coef(lm(conso ~ pib, data = z))[[2]],
       DMC = dmc(conso ~ pib, ~ A, z)$table["pib", "b"])
round(rbind(beta2 = b, multiplicateur = 1 / (1 - b)), 3)
