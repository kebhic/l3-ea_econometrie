# Application 3 (chapitre 4) : Peut-on croire la droite des 175 pays ?
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
# Lire d'abord le cours PDF de l'application, et faire le calcul à la main. Ce script vient après.
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")   # fonctions du cours

# --- Première question : la forme est-elle bonne ? ---
monde <- read.csv("data/pays_2019.csv")
niv <- lm(conso_hab ~ pib_hab, data = monde)
lgs <- lm(log(conso_hab) ~ log(pib_hab), data = monde)

round(rbind(niveaux = reset_base(niv), logarithmes = reset_base(lgs)), 2)

# --- Deuxième question : la variance est-elle constante ? ---
round(rbind(niveaux = bp_base(niv), logarithmes = bp_base(lgs)), 3)
e <- function(m) c(usuelle = sqrt(vcov(m)[2, 2]), HC3 = se_robuste(m, "HC3")[[2]])
round(rbind(niveaux = e(niv), logarithmes = e(lgs)), 4)

# --- Troisième question : quelques pays décident-ils pour tous ? ---
D <- cooks.distance(niv); o <- order(-D)[1:5]
data.frame(pays = monde$pays[o], cook = round(D[o], 2), levier = round(hatvalues(niv)[o], 3),
           residu = round(rstandard(niv)[o], 2), pib = round(monde$pib_hab[o], 1))
pente <- function(j) coef(if (j) update(niv, subset = -o[seq_len(j)]) else niv)[[2]]
round(sapply(c(tous = 0, sans_1 = 1, sans_2 = 2, sans_3 = 3), pente), 3)

# --- Un cas célèbre : quand les variables disent la même chose ---
L <- read.csv("data/longley.csv")
lg <- lm(emploi ~ ., data = L)
round(cbind(summary(lg)$coefficients[-1, c(1, 3, 4)], VIF = vif_base(lg)), 3)
round(summary(lg)$r.squared, 3)

petit <- lm(emploi ~ pnb + chomeurs, data = L)
dL <- as.data.frame(lapply(L, diff)); var1 <- lm(emploi ~ pnb, data = dL)
round(rbind(six_variables = summary(lg)$coefficients["pnb", 1:3],
            deux_variables = summary(petit)$coefficients["pnb", 1:3],
            en_variations = summary(var1)$coefficients["pnb", 1:3]), 3)

# --- Réponse de l'exercice 3 (chercher d'abord seul) ---
j <- order(-cooks.distance(lgs))[1:3]
round(c(tous = coef(lgs)[[2]], sans_trois = coef(update(lgs, subset = -j))[[2]]), 3)
