# Application 9 (chapitre 10) : Une étude complète, du début à la fin
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
# Lire d'abord le cours PDF de l'application, et faire le calcul à la main. Ce script vient après.
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")   # fonctions du cours

# --- Phase 2. Préparer ---
sal <- read.csv("data/salaires_1976.csv")
sapply(sal[, c("salaire", "educ", "exper")], range)
c(n = nrow(sal), manquantes = sum(is.na(sal)), femmes = sum(sal$femme),
  moins_de_6_ans = sum(sal$educ < 6))

# --- Phase 3. Estimer, pas à pas ---
m1 <- lm(log(salaire) ~ educ, data = sal)
m2 <- update(m1, . ~ . + exper + I(exper^2))
m3 <- update(m2, . ~ . + femme + marie + urbain)
round(tableau("educ", m1, m2, m3), 3)
c(SCR2 = deviance(m2), SCR3 = deviance(m3))

round(c(RESET = reset_base(m3)[["p"]], BP = bp_base(m3)[["p"]],
        JB = jb_base(m3)[["p"]]), 4)

# --- On revient en arrière ---
m4 <- update(m3, . ~ . + I(educ^2) + femme:marie)
round(c(RESET = reset_base(m4)[["p"]], R2 = summary(m4)$r.squared), 3)
b <- coef(m4); se <- se_robuste(m4)
round(cbind(b, se, t = b / se), 4)

# --- Réponse de l'exercice 3 (chercher d'abord seul) ---
rendement <- function(m, e) coef(m)[["educ"]] + 2 * coef(m)[["I(educ^2)"]] * e
m5 <- update(m4, subset = educ >= 6)
round(rbind(tous = rendement(m4, c(12, 16)),
            "six ans ou plus" = rendement(m5, c(12, 16))), 3)

# --- Dans les diapositives, en plus : l'Algérie, le long terme (cointégration) ---
dz <- read.csv("data/algerie_1960_2019.csv")
f <- function(debut) { k <- dz[dz$annee >= debut, ]
  c(long_terme = coef(lm(log(conso) ~ log(pib), k))[[2]],
    coint(log(k$conso), log(k$pib))) }
round(sapply(c(d1960 = 1960, d1965 = 1965, d1970 = 1970), f), 2)
