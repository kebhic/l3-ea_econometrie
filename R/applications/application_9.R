# Application 9 (chapitre 10) : Une étude réelle : le salaire
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f)   # fonctions du cours

# --- Phase 2 : préparer ---
sal <- read.csv("data/salaires_1976.csv")
sapply(sal[, c("salaire", "educ", "exper")], range)
c(manquantes = sum(is.na(sal)), femmes = sum(sal$femme))

# --- Phase 3 : estimer pas à pas ---
m1 <- lm(log(salaire) ~ educ, data = sal)
m2 <- update(m1, . ~ . + exper + I(exper^2))
m3 <- update(m2, . ~ . + femme + marie + urbain)
m4 <- update(m3, . ~ . + anciennete)
round(tableau("educ", m1, m2, m3, m4), 3)

# --- Phase 3 : diagnostiquer ---
p <- c(RESET = reset_base(m3)[["p"]], BP = bp_base(m3)[["p"]],
       JB = jb_base(m3)[["p"]])
round(p, 4)

# --- Et l'Algérie ? Le long terme ---
dz <- read.csv("data/algerie_1960_2019.csv")
f <- function(debut) { k <- dz[dz$annee >= debut, ]
  c(long_terme = coef(lm(log(conso) ~ log(pib), k))[[2]],
    coint(log(k$conso), log(k$pib))) }
round(sapply(c(d1960 = 1960, d1965 = 1965, d1970 = 1970), f), 2)
