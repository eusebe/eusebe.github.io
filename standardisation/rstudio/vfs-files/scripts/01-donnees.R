# ========================================================================
# TP standardisation - Les données
# ========================================================================
#
# Énoncé et explications : page « Les données » du TP en ligne
# https://eusebe.github.io/standardisation/donnees.html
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
library(gtsummary)
load("df.RData")


# ------------------------------------------------------------------------
# Présentation
# ------------------------------------------------------------------------

# Avec les outils du cours de ce matin, déterminez sur quelles variables il
# faudra ajuster l'analyse pour estimer l'effet de la greffe fécale sur le
# décès à 1 an.

# ------------------------------------------------------------------------
# Contrôle de l'importation
# ------------------------------------------------------------------------

# Chargez la base de données. Vous n'avez rien à modifier dans le bloc de
# code interactif ci-dessous : cliquez simplement sur "Run Code" (ou utilisez
# le raccourci clavier Ctrl+Enter).
load("df.RData")

# Contrôlez ces éléments dans la dataframe df, et affichez les données des 5
# premiers individus.
## À vous :




# ------------------------------------------------------------------------
# Description par groupe de traitement
# ------------------------------------------------------------------------

library(gtsummary)
tbl_summary(df,
            include = c(age, sexe.f, tabac.f, alcool.f, logbili, vih.f, deces1an),
            by = trt.f,
            statistic = all_continuous() ~ "{mean} ({sd})") |>
  as_gt() |>
  print(view = TRUE)

# Interprétez ce tableau comparatif. Ce descriptif impacte-t-il la suite de
# l'analyse ?
# Excluez les individus VIH+ de la base de données. Supprimez également les
# colonnes vih et vih.f, qui ne seront plus utiles.
## À vous :




# ------------------------------------------------------------------------
# Analyse non ajustée
# ------------------------------------------------------------------------

# Estimez la proportion de décès à 1 an dans chaque groupe de traitement,
# puis la différence de risque (traités moins non traités). Vous pouvez
# utiliser la fonction tapply(x, groupe, mean), qui calcule la moyenne de x
# dans chaque groupe.
## À vous :



# La greffe fécale augmente-t-elle le risque de décès à 1 an ?
