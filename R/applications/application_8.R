# Application 8 (chapitre 9) : La consommation et le PIB de l'Algérie
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
# Lire d'abord le cours PDF de l'application, et faire le calcul à la main. Ce script vient après.
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")   # fonctions du cours

# --- L'estimation avec R ---
dz <- read.csv("data/algerie_1960_2019.csv")
lc <- log(dz$conso); ly <- log(dz$pib)
niveau <- lm(lc ~ ly); difference <- lm(diff(lc) ~ diff(ly))
f <- function(m) c(summary(m)$coefficients[2, 1:3], R2 = summary(m)$r.squared,
                   DW = dw(m), BG = bg(m)[["LM"]])
round(rbind(niveau = f(niveau), difference = f(difference)), 2)

# --- Les séries ont-elles une racine unitaire ? ---
round(rbind(PIB = adf(ly, p = 1, tendance = TRUE),
            conso = adf(lc, p = 1, tendance = TRUE),
            croissance_PIB = adf(diff(ly), p = 1),
            croissance_conso = adf(diff(lc), p = 1)), 2)

# --- Le résultat est-il solide ? ---
debut <- function(a) {
  k <- dz$annee >= a; m <- lm(diff(lc[k]) ~ diff(ly[k])); s <- summary(m)
  c(n = nobs(m), b = coef(m)[[2]], se = s$coefficients[2, 2], R2 = s$r.squared) }
round(rbind("depuis 1960" = debut(1960), "depuis 1965" = debut(1965),
            "depuis 1970" = debut(1970)), 2)

# --- Réponse de l'exercice 3 (chercher d'abord seul) ---
set.seed(2026)
essai <- function(n = 60) { x <- cumsum(rnorm(n)); y <- cumsum(rnorm(n))   # aucun lien
  t <- function(m) abs(summary(m)$coefficients[2, 3])
  c(niveau = t(lm(y ~ x)) > 2, difference = t(lm(diff(y) ~ diff(x))) > 2) }
rowMeans(replicate(1000, essai()))
