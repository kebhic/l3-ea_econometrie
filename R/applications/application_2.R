# Application 2 (chapitre 3) : La richesse, le capital et le travail
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
# Lire d'abord le cours PDF de l'application, et faire le calcul à la main. Ce script vient après.
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")   # fonctions du cours

# --- L'estimation avec 175 pays ---
monde <- read.csv("data/pays_2019.csv")
libre <- lm(log(pib) ~ log(capital) + log(emploi), data = monde)
round(summary(libre)$coefficients, 3)
round(c(R2 = summary(libre)$r.squared, somme = sum(coef(libre)[2:3])), 3)

# --- Tester les rendements constants, à la main ---
monde$y <- monde$pib / monde$emploi; monde$k <- monde$capital / monde$emploi
contraint <- lm(log(y) ~ log(k), data = monde)
round(c(SCR_libre = deviance(libre), SCR_contraint = deviance(contraint), beta = coef(contraint)[[2]]), 3)

# --- Vérifier ---
round(rbind(BP = bp_base(contraint)[c("LM", "p")], RESET = reset_base(contraint)[c("F", "p")]), 3)
round(c(usuelle = sqrt(vcov(contraint)[2, 2]), robuste = se_robuste(contraint)[[2]]), 3)
r <- residuals(contraint); names(r) <- monde$iso; round(sort(r)[1:3], 2); round(sort(r, decreasing = TRUE)[1:3], 2)

# --- Le piège : 0,78, c'est trop ---
h <- subset(monde, !is.na(capital_humain))
sans <- lm(log(y) ~ log(k), data = h); avec <- lm(log(y) ~ log(k) + log(capital_humain), data = h)
round(rbind(sans = c(coef(sans), NA), avec = coef(avec)), 3)
c(pays_perdus = nrow(monde) - nrow(h))

# --- Réponse de l'exercice 3 (chercher d'abord seul) ---
round(c(avec = coef(contraint)[[2]], sans = coef(update(contraint, subset = iso != "VEN"))[[2]]), 3)
