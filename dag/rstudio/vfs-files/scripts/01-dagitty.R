# ========================================================================
# TD DAG - exercice sur ordinateur - DAGitty : vérifier l'exercice 4
# ========================================================================
#
# Énoncé et explications : page « DAGitty : vérifier l'exercice 4 » du TP en ligne
# https://eusebe.github.io/dag/dagitty.html
#
# Exécutez le code avec Ctrl+Entrée (Cmd+Entrée sur Mac).
# Attention, contrairement à Rstudio : si une commande est écrite sur
# plusieurs lignes, Ctrl+Entrée sur sa première ligne renvoie une erreur
# (commande incomplète). Sélectionnez d'abord toute la commande (ou tout
# le bloc) à la souris, puis faites Ctrl+Entrée (Cmd+Entrée sur Mac).
# Vos modifications sont gardées dans votre navigateur.
# La correction est dans correction/correction.R.
# ========================================================================


# ------------------------------------------------------------------------
# Coder le DAG
# ------------------------------------------------------------------------

# Codez le DAG de l'exercice 4 et stockez-le dans un objet g. Déclarez U
# comme non mesuré.
## À vous :



coordinates(g) <- list(
  x = c(E = 0.8, F = 3.2, C = 2, A = 0, D = 2, Y = 4, B = 5.2, H = 2, U = 0.4, G = 3.6),
  y = c(E = -2, F = -2, C = -1, A = 0, D = 0, Y = 0, B = 0, H = 1, U = 2, G = 2))
plot(g)


# ------------------------------------------------------------------------
# Les chemins entre A et Y (question 1)
# ------------------------------------------------------------------------

# Listez les chemins entre A et Y sans ajustement. Comparez avec votre
# réponse à la question 1 de l'exercice 4.
## À vous :



# Quels chemins de cette liste ne sont pas des chemins backdoor ?
paths(g, from = "A", to = "Y", Z = c("C", "G"))


# ------------------------------------------------------------------------
# Vérifier un ensemble d'ajustement (question 2)
# ------------------------------------------------------------------------

# Vérifiez vos réponses à la question 2 pour les sept ensembles (a) à (g).
## À vous :



# Pour l'ensemble (a), quel chemin reste ouvert ? Utilisez la fonction paths
# pour le vérifier.
## À vous :



# Pourquoi deux chemins sont-ils ouverts ?

# ------------------------------------------------------------------------
# Les ensembles minimaux (questions 3 et 4)
# ------------------------------------------------------------------------

# Vérifiez votre réponse à la question 3.
## À vous :



# Question 4 : déclarez maintenant E et F comme non mesurés (fonction
# latents), et cherchez à nouveau les ensembles minimaux. Qu'en
# concluez-vous ?
## À vous :



