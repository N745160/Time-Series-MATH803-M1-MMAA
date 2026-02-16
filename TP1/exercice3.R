#Exercice 3:

# 1Choisir les noms de 5 personnes et créer un vecteur nom
nom <- c("Ndiassé", "Mouhamed", "Mansour", "Mbene", "Mame Modou")

# 2 Créer un vecteur age contenant l'âge de ces 5 personnes
age <- c(24, 18, 60, 49, 5)

# 3 Créer un vecteur taille contenant la taille de ces 5 personnes
taille <- c(173, 160, 180, 165, 90)

#4 Créer une base de données composée des colonnes age et taille avec les lignes nommées
base_donnees <- data.frame(age = age, taille = taille, row.names = nom)

#5 Extraire le vecteur taille.grands contenant la taille des personnes de plus de 170 cm
taille.grands <- base_donnees$taille[taille > 170]

# 6 Extraire le vecteur age.taille.grandes contenant l'age des personnes de plus de 170 cm
age.taille.grands <- base_donnees$age[taille > 170]

