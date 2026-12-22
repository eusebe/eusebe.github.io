# ========================================================================
# TP émulation d'essai cible - Présentation du TP et chargement des données {.unnumbered}
# ========================================================================
#
# Énoncé et explications : page « Présentation du TP et chargement des données {.unnumbered} » du TP en ligne
# https://eusebe.github.io/emulation/presentation.html
#
# Exécutez le code avec Ctrl+Entrée (Cmd+Entrée sur Mac).
# Attention, contrairement à Rstudio : si une commande est écrite sur
# plusieurs lignes, Ctrl+Entrée sur sa première ligne renvoie une erreur
# (commande incomplète). Sélectionnez d'abord toute la commande (ou tout
# le bloc) à la souris, puis faites Ctrl+Entrée (Cmd+Entrée sur Mac).
# Vos modifications sont gardées dans votre navigateur.
# Les données (df.csv) sont dans le dossier de travail.
# La correction est dans correction/correction.R.
# ========================================================================


# ------------------------------------------------------------------------
# Présentation
# ------------------------------------------------------------------------

## Préparation (déjà faite dans la page web)
library(survival)


# ------------------------------------------------------------------------
# Objectifs
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Chargement des packages et des données
# ------------------------------------------------------------------------

# Chargez le package survival, et importez la base de données df.csv. Vous
# appellerez la dataframe df. Vous n'avez rien à modifier dans le bloc de
# code interactif ci-dessous : cliquez simplement
# sur ![](ressources/run_code.png) (ou utilisez le raccourci clavier
# Ctrl+Enter) pour exécuter son contenu.
library(survival)
df <- read.csv("df.csv")


# ------------------------------------------------------------------------
# Contrôle de l'importation
# ------------------------------------------------------------------------

# Contrôlez chacun de ces éléments dans la dataframe df, et affichez les
# données des 5 premiers individus. Passez du temps à comprendre comment est
# structurée la base de données (une ligne par individu et par visite
# \Rightarrow une ou plusieurs lignes par individu).
## A vous de jouer !

