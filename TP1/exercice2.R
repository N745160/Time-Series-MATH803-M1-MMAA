#Exercice 2:

#1 Saisir la variable poids
poids <- c(28, 27.5, 27, 28, 30.5, 30, 31, 29.5, 30, 31, 31, 31.5, 32, 30, 30.5)

# 2 Saisir la variable poids1
poids1 <- c(40, 39, 41, 37.5, 43)

# 3 Créer la variable nouveau.poids
nouveau.poids <- c(rep(poids1, times = 2), poids[6:15])

# 4) Enregistrer dans votre repertoire de travail la variable nouveau.poids dans un fichier txt
write.table(nouveau.poids, file = "nouveau_poids.txt")

#Afficher les résultats
print(poids)
print(poids1)
print(nouveau.poids)