# ========================================================================
# TD DAG - exercice sur ordinateur - Simulation du biais M
# ========================================================================
#
# Énoncé et explications : page « Simulation du biais M » du TP en ligne
# https://eusebe.github.io/dag/simulation.html
#
# Exécutez le code ligne par ligne avec Ctrl+Entrée (Cmd+Entrée sur Mac).
# Vos modifications sont gardées dans votre navigateur.
# La correction est dans correction/correction.R.
# ========================================================================

library(dagitty)
gm <- dagitty("dag {
  U1 [latent]
  U2 [latent]
  U1 -> {A C}
  U2 -> {C Y}
  A -> Y
}")
coordinates(gm) <- list(x = c(U1 = 0, U2 = 2, C = 1, A = 0, Y = 2),
                        y = c(U1 = -1, U2 = -1, C = -0.5, A = 0, Y = 0))
plot(gm)

# D'après dagitty, faut-il ajuster sur C ? Utilisez les fonctions
# adjustmentSets et isAdjustmentSet (il faut avoir exécuté le bloc
# précédent).
## À vous :




# ------------------------------------------------------------------------
# Les données simulées
# ------------------------------------------------------------------------

set.seed(2026)
n <- 100000
U1 <- rnorm(n)
U2 <- rnorm(n)
C <- U1 + U2 + rnorm(n)
A <- rbinom(n, 1, plogis(U1))
Y <- 1 * A + 2 * U2 + rnorm(n)

# (a) Calculez les corrélations entre C et A, et entre C et Y (fonction cor).
# Un critère "statistique" conduirait-il à ajuster sur C ?
## À vous :



# (b) Estimez l'effet de A sur Y avec les modèles lm(Y ~ A), lm(Y ~ A + C) et
# lm(Y ~ A + C + U1). Commentez.
## À vous :



