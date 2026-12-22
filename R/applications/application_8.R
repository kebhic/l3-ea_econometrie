# Application 8 (chapitre 9) : L'Algérie, 1960–2019
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f)   # fonctions du cours

# --- Niveau ou différence ? ---
dz <- read.csv("data/algerie_1960_2019.csv")
lc <- log(dz$conso); ly <- log(dz$pib)
niveau <- lm(lc ~ ly); differ <- lm(diff(lc) ~ diff(ly))
f <- function(m) c(pente = coef(m)[[2]], R2 = summary(m)$r.squared,
                   DW = dw(m), BG = bg(m)[["LM"]])
round(rbind(niveau = f(niveau), difference = f(differ)), 2)

# --- Les tests de racine unitaire ---
round(rbind(PIB = adf(ly, p = 1, tendance = TRUE),
            conso = adf(lc, p = 1, tendance = TRUE),
            croissance_PIB = adf(diff(ly), p = 1),
            croissance_conso = adf(diff(lc), p = 1)), 2)
