# ========================================================================
# TP g-methods - Estimation par g-computation
# ========================================================================
#
# Énoncé et explications : page « Estimation par g-computation » du TP en ligne
# https://eusebe.github.io/gmethods/partie3.html
#
# Exécutez le code avec Ctrl+Entrée (Cmd+Entrée sur Mac).
# Attention, contrairement à Rstudio : si une commande est écrite sur
# plusieurs lignes, Ctrl+Entrée sur sa première ligne renvoie une erreur
# (commande incomplète). Sélectionnez d'abord toute la commande (ou tout
# le bloc) à la souris, puis faites Ctrl+Entrée (Cmd+Entrée sur Mac).
# Vos modifications sont gardées dans votre navigateur.
# Les données (data.RData) sont dans le dossier de travail.
# La correction est dans correction/correction.R.
# ========================================================================

## Préparation (déjà faite dans la page web)
library(gfoRmula)
load("data.RData")


# ------------------------------------------------------------------------
# Objectifs
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Application de la g-computation paramétrique étape par étape
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Estimation des différents modèles
# ------------------------------------------------------------------------


# 1) A partir de la dataframe df, estimez deux modèles de régression
# linéaire. Pour le premier, la variable à expliquer sera L1 et les variables
# explicatives seront A0 et L0. Pour le deuxième, la variable à expliquer
# sera L2 et les variables explicatives seront A1, L1, A0 et L0. Stockez les
# résultats dans des objets nommés modL1 et modL2, respectivement.
## A vous de jouer !


# 2) A partir de la dataframe df, estimez un modèle de régression linéaire.
# La variable à expliquer sera Y et les variables explicatives seront toutes
# les autres variables de la dataframe. Stockez le résultat dans un objet
# nommé modY.
## A vous de jouer !


# ------------------------------------------------------------------------
# Simulations à partir des modèles estimés
# ------------------------------------------------------------------------


# 1) Créez une copie carbone de la dataframe df nommée df000. Dans la
# dataframe df000, attribuez la valeur 0 aux variables A0, A1 et A2
## A vous de jouer !


# 2) Dans la dataframe df000, prédisez de nouvelles valeurs pour la variable
# L1 à partir du modèle stocké dans modL1 à l'aide de la fonction predict().
# Afin d'ajouter une variabilité "crédible" à ces prédictions, ajoutez-y une
# erreur aléatoire, de distribution normale, centrée, et d'écart-type
# sd(modL1$residuals).
## A vous de jouer !


# 3) Dans la dataframe df000, prédisez de nouvelles valeurs pour la variable
# L2 à partir du modèle stocké dans modL2 à l'aide de la fonction predict().
# Afin d'ajouter une variabilité "crédible" à ces prédictions, ajoutez-y une
# erreur aléatoire, de distribution normale, centrée, et d'écart-type
# sd(modL2$residuals).
## A vous de jouer !


# 4) Dans la dataframe df000, prédisez de nouvelles valeurs pour la variable
# Y à partir du modèle stocké dans modY à l'aide de la fonction predict() (il
# n'y a pas besoin ici d'ajouter une erreur aléatoire, qui n'aurait pas
# d'impact sur la moyenne de Y, mais qui ajouterait de l'imprécision dans son
# estimation).
## A vous de jouer !


# 5) Estimez la moyenne de la variable Y dans la dataframe originale df, et
# la moyenne de la variable Y dans la dataframe df000.
## A vous de jouer !

# Recommencez les étapes 1 à 5 précédentes pour obtenir une estimation de la
# moyenne de la variable Y si tous les individus avaient reçu le traitement à
# la première visite, et n'avaient pas reçu le traitement aux visites
# suivantes. Vous nommerez la copie de la dataframe originale df100.
## A vous de jouer !

# Recommencez les étapes 1 à 5 précédentes pour obtenir une estimation de la
# moyenne de la variable Y si tous les individus avaient reçu le traitement à
# la deuxième visite, et n'avaient pas reçu le traitement aux autres visites.
# Vous nommerez la copie de la dataframe originale df010.
## A vous de jouer !

# Recommencez les étapes 1 à 5 précédentes pour obtenir une estimation de la
# moyenne de la variable Y si tous les individus avaient reçu le traitement à
# la troisième visite, et n'avaient pas reçu le traitement aux autres
# visites. Vous nommerez la copie de la dataframe originale df001.
## A vous de jouer !


# ------------------------------------------------------------------------
# Comparaison des devenirs contrefactuels
# ------------------------------------------------------------------------

# Estimez la différence entre les moyennes de la variable Y dans les
# dataframes df100, df010 et df001, avec la moyenne de la variable Y dans la
# dataframe df000.
## A vous de jouer !


# ------------------------------------------------------------------------
# BONUS (facultatif, à faire chez vous) -- g-computation paramétrique avec le package gfoRmula
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Chargement du package
# ------------------------------------------------------------------------

library(gfoRmula)


# ------------------------------------------------------------------------
# Paramètres de la fonction gformula
# ------------------------------------------------------------------------

## Nom de la variable avec l'identifiant de l'individu dans la base au format long
id <- "id"
## Nom de la variable temps
time_name <- "time" 
## Nom des covariables (y compris l'exposition A)
covnames <- c("L", "A") 
## Type de chaque covariable 
covtypes <- c("normal", "binary") 
## --- Extrait de la documentation : 
## The possible "types" are: "binary", "normal", 
## "categorical", "bounded normal", "zero-inflated normal", 
## "truncated normal", "absorbing", "categorical time", and "custom"

## Nom de la variable outcome 
outcome_name <- "Y" 
## Type de l'outcome
outcome_type <- 'continuous_eof' 
## --- Extrait de la documentation : 
## The possible "types" are: "survival", "continuous_eof", and "binary_eof"

## Les modèles utilisés dans la gformula sont ajustés 
## sur toutes les valeurs précédentes (l'historique) des variables 
## => La fonction va créer elle-même des colonnes 
## dont les valeurs sont décalées ("lagged")
## (il n'est pas possible d'indiquer des colonnes déjà créées dans ce but 
## dans la dataframe)
##
## `histvars` liste les variables pour lesquelles il faut créer des décalages
## `histories` la fonction à appliquer pour créer l'historique
histvars <- list(c("A", "L"))
histories <- c(lagged)
## --- Extrait de la documentation : 
## Possible values are lagged, cumavg, lagavg

## Liste des modèles à ajuster pour les variables incluses dans `covnames`
covparams <- list(covmodels = c(
  L ~ lag1_A + lag2_A + lag1_L + lag2_L + as.factor(time), ## modèle pour L
  A ~ lag1_A + lag2_A + L + lag1_L + lag2_L + as.factor(time) ## modèle pour A
  ## => Notez l'utilisation des variables décalées (préfixe 'lag<x>_' 
  ## pour chaque covariable)
))
## Concernant le modèle pour A (qui n'est habituellement pas nécessaire, 
## et que nous n'avons pas utilisé dans l'analyse réalisée sans ce package)
## --- Extrait de la documentation : 
## It is also possible to simulate what would have happened under no intervention, 
## that is if the subjects chose their treatments under the same mechanism as was 
## present in the observational data. 
## For this to be possible, a parametric model for treatment assignment given 
## treatment and confounder history must also be specified.
## Ref : https://journals.sagepub.com/doi/pdf/10.1177/1536867X1201100401
## Section 'Simulating under the observational regime'
## (cf. cours, diapositive "Simuler sans intervention")

## Modèle pour l'outcome
ymodel <- Y ~ A + lag1_A + lag2_A + L + lag1_L + lag2_L

## Liste des variables sur lesquelles une "intervention" va être réalisée
intvars <- list('A', 'A', 'A', 'A', 'A', 'A', 'A')
## Liste des différentes interventions à évaluer
interventions <- list(
  list(c(static, 0, 0, 0)), ## Aucun traitement
  list(c(static, 1, 0, 0)), ## Traitement au premier temps
  list(c(static, 0, 1, 0)), ## etc
  list(c(static, 0, 0, 1)), ## 
  list(c(static, 1, 0, 1)), ## Ajout par rapport à l'analyse sans ce package
  list(c(static, 1, 1, 0)), ## (idem ici, et ligne suivante)
  list(c(static, 1, 1, 1))
)
## Chaines de caractère descriptives des différentes interventions
int_descript <- c("000", "100", "010", "001", "101", "110", "111")


# ------------------------------------------------------------------------
# Exécution de la fonction gformula
# ------------------------------------------------------------------------

nsimul <- 10000
res_gformula <- gformula(obs_data = ldf,
                         id = id, time_name = time_name,
                         covnames = covnames, outcome_name = outcome_name,
                         outcome_type = outcome_type, covtypes = covtypes,
                         covparams = covparams, ymodel = ymodel,
                         intvars = intvars, interventions = interventions,
                         int_descript = int_descript, ref_int = 1,
                         histories = histories, histvars = histvars, 
                         nsimul = nsimul, seed = 1234)


# ------------------------------------------------------------------------
# Résultats
# ------------------------------------------------------------------------

plot(res_gformula)

cbind("Int. description" = c("Observed", int_descript), res_gformula$result)


# ------------------------------------------------------------------------
# BONUS (facultatif, à faire chez vous) -- g-computation séquentielle
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Si personne n'avait jamais reçu de traitement A_0 = 0, A_1 = 0, A_2 = 0
# ------------------------------------------------------------------------

# Modèle pour Y en fonction de tout l'historique (jusqu'au temps 2 ici)
mod2 <- glm(Y ~ A0 + A1 + A2 + L0 + L1 + L2, data = df)

df000 <- df # Copie carbone de toute la base
df000$A0 <- df000$A1 <- df000$A2 <- 0 # Toutes les expositions à la valeur 0
# Prédictions pour Y si personne n'avait été exposé tout au long du suivi
df$Y2 <- predict(mod2, newdata = df000) 

# Modèle pour Y2 en fonction de l'historique jusqu'au temps 1
mod1 <- glm(Y2 ~ A0 + A1 + L0 + L1, data = df)

# Prédictions pour Y2 si personne n'avait été exposé jusqu'au temps 1
df$Y1 <- predict(mod1, newdata = df000)

# Modèle pour Y1 en fonction des données initiales 
# (au temps 0 => on ne peut pas reculer plus !)
mod0 <- glm(Y1 ~ A0 + L0, data = df)
# Prédictions pour Y1 si personne n'avait été exposé au temps 0
df$Y000 <- predict(mod0, newdata = df000)
mean(df$Y000)


# ------------------------------------------------------------------------
# Monde contrefactuel : A_0 = 1, A_1 = 0, A_2 = 0
# ------------------------------------------------------------------------

df100 <- df
df100$A0 <- 1
df100$A1 <- 0
df100$A2 <- 0
mod2 <- glm(Y ~ A0 + A1 + A2 + L0 + L1 + L2, data = df)
df$Y2 <- predict(mod2, newdata = df100)
mod1 <- glm(Y2 ~ A0 + A1 + L0 + L1, data = df)
df$Y1 <- predict(mod1, newdata = df100)
mod0 <- glm(Y1 ~ A0 + L0, data = df)
df$Y100 <- predict(mod0, newdata = df100)
mean(df$Y100)


# ------------------------------------------------------------------------
# Monde contrefactuel : A_0 = 0, A_1 = 1, A_2 = 0
# ------------------------------------------------------------------------

df010 <- df
df010$A0 <- 0
df010$A1 <- 1
df010$A2 <- 0
mod2 <- glm(Y ~ A0 + A1 + A2 + L0 + L1 + L2, data = df)
df$Y2 <- predict(mod2, newdata = df010)
mod1 <- glm(Y2 ~ A0 + A1 + L0 + L1, data = df)
df$Y1 <- predict(mod1, newdata = df010)
mod0 <- glm(Y1 ~ A0 + L0, data = df)
df$Y010 <- predict(mod0, newdata = df010)
mean(df$Y010)


# ------------------------------------------------------------------------
# Monde contrefactuel : A_0 = 0, A_1 = 0, A_2 = 1
# ------------------------------------------------------------------------

df001 <- df
df001$A0 <- 0
df001$A1 <- 0
df001$A2 <- 1
mod2 <- glm(Y ~ A0 + A1 + A2 + L0 + L1 + L2, data = df)
df$Y2 <- predict(mod2, newdata = df001)
mod1 <- glm(Y2 ~ A0 + A1 + L0 + L1, data = df)
df$Y1 <- predict(mod1, newdata = df001)
mod0 <- glm(Y1 ~ A0 + L0, data = df)
df$Y001 <- predict(mod0, newdata = df001)
mean(df$Y001)


# ------------------------------------------------------------------------
# Comparaison des devenirs contrefactuels
# ------------------------------------------------------------------------

mean(df$Y100) - mean(df$Y000) # traité au temps 0 vs jamais traité
mean(df$Y010) - mean(df$Y000) # traité au temps 1 vs jamais traité
mean(df$Y001) - mean(df$Y000) # traité au temps 2 vs jamais traité

