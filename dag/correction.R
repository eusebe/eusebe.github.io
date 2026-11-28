# ========================================================================
# Script de correction : TD DAG - exercice sur ordinateur
# ========================================================================

library(dagitty)


# ========================================================================
# DAGitty : vérifier l'exercice 4
# ========================================================================

# --- Coder le DAG

library(dagitty)
g <- dagitty("dag {
  U [latent]
  E -> {A C}
  F -> {C Y}
  C -> {A Y}
  U -> {A G}
  G -> Y
  A -> {D H}
  D -> Y
  Y -> H
  B -> Y
}")
g

coordinates(g) <- list(
  x = c(E = 0.8, F = 3.2, C = 2, A = 0, D = 2, Y = 4, B = 5.2, H = 2, U = 0.4, G = 3.6),
  y = c(E = -2, F = -2, C = -1, A = 0, D = 0, Y = 0, B = 0, H = 1, U = 2, G = 2))
plot(g)

# --- Les chemins entre A et Y (question 1)

paths(g, from = "A", to = "Y")

paths(g, from = "A", to = "Y", Z = c("C", "G"))

# --- Vérifier un ensemble d'ajustement (question 2)

ensembles <- list(a = c("C", "G"),
                  b = c("C", "E", "G"),
                  c = c("B", "C", "F", "G"),
                  d = c("E", "F", "G"),
                  e = c("C", "D", "E", "G"),
                  f = c("C", "E", "G", "H"),
                  g = c("C", "E", "F", "G"))
sapply(ensembles, function(Z) isAdjustmentSet(g, Z, exposure = "A", outcome = "Y"))

p <- paths(g, from = "A", to = "Y", Z = c("C", "G"))
p$paths[p$open] # chemins ouverts quand on ajuste sur C et G

# --- Les ensembles minimaux (questions 3 et 4)

adjustmentSets(g, exposure = "A", outcome = "Y")

g2 <- g
latents(g2) <- c("U", "E", "F")
adjustmentSets(g2, exposure = "A", outcome = "Y") # aucun ensemble


# ========================================================================
# Simulation du biais M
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

adjustmentSets(gm, exposure = "A", outcome = "Y") # ensemble vide : {}
isAdjustmentSet(gm, "C", exposure = "A", outcome = "Y")

# --- Les données simulées

set.seed(2026)
n <- 100000
U1 <- rnorm(n)
U2 <- rnorm(n)
C <- U1 + U2 + rnorm(n)
A <- rbinom(n, 1, plogis(U1))
Y <- 1 * A + 2 * U2 + rnorm(n)

cor(C, A)
cor(C, Y)

coef(lm(Y ~ A))["A"]
coef(lm(Y ~ A + C))["A"]
coef(lm(Y ~ A + C + U1))["A"]

