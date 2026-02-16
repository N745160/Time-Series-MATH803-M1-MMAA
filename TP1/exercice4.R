# Exercice 4:

# Définir une fonction qui prend en argument deux réels x et y et une matrice M
ma_fonction <- function(x, y, M) {
  # 1 Calculer x + y
  somme <- x + y
  
  # 2 Compter le nombre de coefficients de M dans l'intervalle [x, y] avec une boucle
  dans_intervalle <- 0
  n <- nrow(M)
  p <- ncol(M)
  
  for (i in 1:n) {
    for (j in 1:p) {
      if (M[i, j] >= x && M[i, j] <= y) {
        dans_intervalle <- dans_intervalle + 1
      }
    }
  }
  
  #3 Créer la matrice M' dont les termes sont modifiés selon les indices
  M_prime <- M
  for (i in 1:n) {
    for (j in 1:p) {
      if (i %% 2 == 0 && j %% 2 == 0) {
        M_prime[i, j] <- x
      }
    }
  }
  
  #Retourner les résultats sous forme d'une liste
  return(list(
    somme = somme,
    dans_intervalle = dans_intervalle,
    M_prime = M_prime
  ))
}

#Tester la fonction avec x = 3, y = 7, et M
x <- 3
y <- 7
M <- matrix(c(1, 5, 9, 2, 6, 10, 3, 7, 11, 4, 8, 12), nrow = 4, byrow = TRUE)

#Appeler la fonction
resultat <- ma_fonction(x, y, M)

#Afficher les résultats
print("Somme de x + y :")
print(resultat$somme)

print("Nombre de coefficient dans l'intervale [x, y] :")
print(resultat$dans_intervalle)

print("Matrice M' :")
print(resultat$M_prime)
