#Exercice 6:

#Données des variables X et Y
X <- c(3, 4, 4, 17, 24, 45, 55, 68, 73)
Y <- c(0.9, 1.3, 1, 2.4, 2.8, 4.4, 5.2, 6.3, 6.6)

#1. Tracer le nuage de points de X en fonction de Y
plot(X, Y, main = "Nuage de points de X en fonction de Y",
     xlab = "Taux de fibres oxydatives (X)", ylab = "Teneur en lipides (Y)", pch = 19, col = "blue")

# 2.Observer une liaison linéaire
# A partir du graphe, on peut bien observer une liaison linéaire entre ces points.

# 3.Calculer la droite des moindres carrés
modele <- lm(Y ~ X)

#4) Extraire les coefficients de la droite (intercept et pente)
coefficients <- coef(modele)

#5)Tracer la droite sur le même graphique
abline(modele, col = "red", lwd = 2)

# 6.Estimation plausible de Y pour x = 28
x_estime <- 28
y_estime <- coefficients[1] + coefficients[2] * x_estime

# 7 Calculer les écarts entre les valeurs observées et estimées pour tous les points
valeurs_estimees <- fitted(modele)
ecarts <- Y - valeurs_estimees

# 8 Calculer le coefficient de détermination R2
R2 <- summary(modele)$r.squared

# 9 Résumé des résultats du modèle
resume_modele <- summary(modele)

#10 Test de normalité sur les résidus
shapiro_test <- shapiro.test(resid(modele))

#11 Calculer un intervalle de confiance à 95% pour les paramètres
ic <- confint(modele, level = 0.95)

#Affichage des résultat
print("Coefficients de la droite des moindres carrés (intercept et pente) :")
print(coefficients)

print(paste("Estimation de Y pour X =", x_estime, ":"))
print(y_estime)

print("Écarts entre les valeurs observées et estimées :")
print(ecarts)

print(paste("Coefficient de détermination R² :"))
print(R2)

print("Résumé du modèle :")
print(resume_modele)

print("Test de normalité sur les résidus :")
print(shapiro_test)

print("Intervalle de confiance à 95% pour les paramètres :")
print(ic)
