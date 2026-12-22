# Application 5 (chapitre 6) : Données réelles : 526 salaires
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f)   # fonctions du cours

# --- Les résultats ---
w <- read.csv("data/salaires_1976.csv")
f <- list(A = log(salaire) ~ educ,
  B = log(salaire) ~ educ + exper + I(exper^2),
  C = log(salaire) ~ educ + exper + I(exper^2) + anciennete +
      femme * marie + urbain,
  D = log(salaire) ~ (educ + exper + I(exper^2) + anciennete +
      femme + marie + urbain)^2)
round(t(sapply(f, function(g) c(criteres(lm(g, w))[c(1, 3, 4, 6)],
                                CV10 = vc_blocs(g, w)))), 3)
