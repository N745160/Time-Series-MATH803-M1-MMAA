# Exercice 5:

#Définir une fonction pour calculer la variance
mavariance <- function(X) {
  # Taille du vecteur
  n <- length(X)
  
  # Moyenne du vecteur
  moyenne <- sum(X) / n
  
  # Variance selon la formule : 1/(n-1) * sum((Xi - X)^2)
  variance <- sum((X - moyenne)^2) / (n - 1)
  
  # Retourner la variance
  return(variance)
}

#Tester la fonction avec un vecteur
X <- c(4, 8, 6, 5, 3, 7, 9)

#Calculer la variance avec la fonction mavariance
ma_variance_resultat <- mavariance(X)

#Comparer avec la fonction intégrée var() de R
variance_integrée <- var(X)

# Afficher les résulats
print("Variance calculée avec mavariance :")
print(ma_variance_resultat)

print("Variance calculée avec la fonction var() de R :")
print(variance_integrée)
