# Application 1 (chapitre 2) : La consommation et le revenu : Keynes avait-il raison ?
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
# Lire d'abord le cours PDF de l'application, et faire le calcul à la main. Ce script vient après.
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")   # fonctions du cours

# --- Les données : 175 pays ---
monde <- read.csv("data/pays_2019.csv")
round(sapply(monde[, c("pib_hab", "conso_hab")], summary), 1)

# --- L'estimation ---
m <- lm(conso_hab ~ pib_hab, data = monde)
b <- coef(m); se <- se_robuste(m)                 # erreurs-types de White
round(cbind(coef = b, usuelle = sqrt(diag(vcov(m))), robuste = se), 3)
round(c(R2 = summary(m)$r.squared, t_zero = b[[2]] / se[[2]], t_un = (b[[2]] - 1) / se[[2]]), 2)
round(b[[2]] + c(-1, 1) * qt(.975, 173) * se[[2]], 2)      # intervalle robuste

# --- Vérifier autrement ---
part <- monde$conso_hab / monde$pib_hab
groupe <- cut(monde$pib_hab, quantile(monde$pib_hab, 0:4 / 4), include.lowest = TRUE,
              labels = c("pauvres", "moyens_bas", "moyens_hauts", "riches"))
round(tapply(part, groupe, mean), 2)
round(c(Algerie = part[monde$iso == "DZA"]), 2)

trois <- order(-cooks.distance(m))[1:3]; monde$pays[trois]
round(rbind(tous = coef(m), sans_trois = coef(update(m, subset = -trois))), 2)

g <- lm(log(conso_hab) ~ log(pib_hab), data = monde)
round(c(elasticite = coef(g)[[2]], robuste = se_robuste(g)[[2]], t_un = (coef(g)[[2]] - 1) / se_robuste(g)[[2]]), 3)

# --- Réponse de l'exercice 3 (chercher d'abord seul) ---
petits <- subset(monde, pib_hab < 15)
p <- lm(conso_hab ~ pib_hab, data = petits)
round(c(n = nobs(p), pente = coef(p)[[2]], robuste = se_robuste(p)[[2]]), 2)
