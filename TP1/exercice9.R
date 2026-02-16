# Exercice 9

# Pour charger les bibliothèque
if (!require("readxl")) install.packages("readxl")
library(readxl)

#1 Charger et aficher le tableau
data <- read_excel("Formulaire.xlsx")
print("Tableau de données :")
print(head(data))

#2 Nombre de personnes utilisant le bus
bus_count <- sum(data$BUS == 1, na.rm = TRUE)
print(paste("Nombre de personnes utilisant le bus :", bus_count))

#3 Calculer le budget moyen et l'écart-type, puis tracer une boxplot
budget_moyen <- mean(data$BUDGET, na.rm = TRUE)
budget_ecart_type <- sd(data$BUDGET, na.rm = TRUE)
print(paste("Budget moyen :", round(budget_moyen, 2)))
print(paste("Écart-type :", round(budget_ecart_type, 2)))
boxplot(data$BUDGET, main = "Boxplot des budgets", ylab = "Budget (€)", col = "blue")

#4 Histogramme des budgets
min_budget <- floor(min(data$BUDGET, na.rm = TRUE)) 
max_budget <- ceiling(max(data$BUDGET, na.rm = TRUE)) 
classes <- seq(min_budget, max_budget, length.out = 10)
hist(data$BUDGET, breaks = classes, main = "Histogramme des budgets", 
     xlab = "Budget (€)", ylab = "Effectifs", col = "green", right = FALSE)

#5 Diagramme en bâton des marques de véhicules et camembert associé
marques <- table(data$MARQUE)
barplot(marques, main = "Diagramme en bâton des marques de véhicules", col = "purple")
pie(marques, main = "Camembert des marques de véhicules", col = rainbow(length(marques)))

# 6Pourcentages des marques de véhicules
marques_pourcentage <- prop.table(marques) * 100
print("Pourcentages des marques de véhicules :")
print(round(marques_pourcentage, 2))

#7 Nombre de personne ayant une voiture personnelle
voiture_personnelle <- sum(data$VOITUREPERSO == "Oui", na.rm = TRUE)
print(paste("Nombre de personnes ayant une voiture personnelle :", voiture_personnelle))

#8 Quantiles des distances parcourues et boxplot
distance_quantiles <- quantile(data$DISTANCE, na.rm = TRUE)
print("Quantiles des distances parcourues :")
print(distance_quantiles)
boxplot(data$DISTANCE, main = "Boxplot des distances parcourues", 
        ylab = "Distance (km)", col = "orange")

#9 Nombre de personnes uniquement le bus
bus_only_count <- sum(data$BUS == 1 & data$VOITUREPERSO == "Non", na.rm = TRUE)
print(paste("Nombre de personnes utilisant uniquement le bus :", bus_only_count))
