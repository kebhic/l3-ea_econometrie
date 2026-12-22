# Application 3 (chapitre 4) : Données réelles
# Économétrie I, L3 EA. À lancer depuis le dossier de l'étudiant (data/ et R/).
for (f in list.files("R", "^fonctions_.*[.]R$", full.names = TRUE)) source(f)   # fonctions du cours
monde <- read.csv("data/pays_2019.csv")

# --- Les tests ---
niv <- lm(conso_hab ~ pib_hab, data = monde)
lgs <- lm(log(conso_hab) ~ log(pib_hab), data = monde)
round(rbind(niveaux = c(bp_base(niv)[1], reset_base(niv)[1]),
            logs    = c(bp_base(lgs)[1], reset_base(lgs)[1])), 1)
round(c(usuelle = sqrt(vcov(niv)[2, 2]),
        robuste = se_robuste(niv, "HC3")[[2]]), 4)

# --- Un cas célèbre : les données de Longley ---
lg <- lm(emploi ~ ., data = read.csv("data/longley.csv"))
round(vif_base(lg), 1)
round(c(R2 = summary(lg)$r.squared, coef(lg)["pnb"]), 3)
