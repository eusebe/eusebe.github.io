# ========================================================================
# TP score de propension - Les données et le déséquilibre initial
# ========================================================================
#
# Énoncé et explications : page « Les données et le déséquilibre initial » du TP en ligne
# https://eusebe.github.io/propension/donnees.html
#
# Exécutez le code avec Ctrl+Entrée (Cmd+Entrée sur Mac).
# Attention, contrairement à Rstudio : si une commande est écrite sur
# plusieurs lignes, Ctrl+Entrée sur sa première ligne renvoie une erreur
# (commande incomplète). Sélectionnez d'abord toute la commande (ou tout
# le bloc) à la souris, puis faites Ctrl+Entrée (Cmd+Entrée sur Mac).
# Vos modifications sont gardées dans votre navigateur.
# Les données (df.RData) sont dans le dossier de travail.
# La correction est dans correction/correction.R.
# ========================================================================

## Préparation (déjà faite dans la page web)
library(survival)
library(gtsummary)
library(cobalt)
library(ggplot2)
load("df.RData")


# ------------------------------------------------------------------------
# Présentation
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Chargement des données
# ------------------------------------------------------------------------

# Chargez la base de données, puis excluez les individus VIH+ et supprimez
# les colonnes vih et vih.f. Vous n'avez rien à modifier dans le bloc de code
# interactif ci-dessous.
load("df.RData")
df <- df[df$vih == 0, ]
df$vih <- NULL
df$vih.f <- NULL
nrow(df)

# Pourquoi a-t-on exclu les individus VIH+ ?

# ------------------------------------------------------------------------
# Survie globale
# ------------------------------------------------------------------------

# Estimez la survie globale de l'ensemble des individus avec l'estimateur de
# Kaplan-Meier (fonction survfit du package survival), puis la survie globale
# selon le groupe de traitement (variable trt). Affichez les probabilités de
# survie à 5 et 10 ans (fonction summary avec l'option times), et tracez les
# courbes de Kaplan-Meier. Stockez les deux estimations dans des objets km et
# km.trt.
## À vous :




# ------------------------------------------------------------------------
# Équilibre initial entre les groupes
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Tableau descriptif
# ------------------------------------------------------------------------

library(gtsummary)
tbl_summary(df,
            include = c(age, sexe.f, tabac.f, alcool.f, logbili),
            by = trt.f,
            statistic = all_continuous() ~ "{mean} ({sd})") |>
  as_gt() |>
  print(view = TRUE)


# ------------------------------------------------------------------------
# Différences standardisées
# ------------------------------------------------------------------------

# Calculez la différence standardisée pour l'âge.
## À vous :



library(cobalt)
diffs <- bal.tab(trt ~ age + sexe.f + tabac.f + alcool.f + logbili,
                 data = df, binary = "std")
diffs
love.plot(diffs, thresholds = 0.1)

library(ggplot2)
ggplot(df, aes(x = logbili, fill = trt.f)) +
  geom_density(alpha = 0.5) +
  theme(legend.position = "bottom")

# Quelles variables sont déséquilibrées ? Lesquelles faudra-t-il inclure dans
# le modèle de propension ?
