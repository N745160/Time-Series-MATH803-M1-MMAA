# Exercice 7

#Charger la série AirPassengers
data("AirPassengers")
serie <- AirPassengers

#Afficher les premières valeurs
print("Premières valeurs de la série AirPassengers :")
print(head(AirPassengers))

print("Résumé statistique de la série AirPassengers :")
print(summary(AirPassengers))

# 1 Représenter
plot(serie, 
     main = "Évolution mensuelle des passagers aériens (1949-1960)", 
     xlab = "Années", 
     ylab = "Nombre de passagers ", 
     col = "blue", 
     type = "o")

# 2 Analyser qualitativement cette série
serie_zoom <- window(serie, start = c(1949, 1), end = c(1950, 12))
plot(serie_zoom, 
     main = "24 premiers mois", 
     xlab = "Mois", 
     ylab = "Nombre de passagers", 
     col = "red", 
     type = "o")

#3 Calculer le nombre moyen de passagers mensuel
moyenne_mensuelle <- mean(serie)
print("Nombre moyen de passagers mensuels :")
print(moyenne_mensuelle)

# 4 Tracer les auto-corrélations et interpreter les resultats
acf(serie, 
    main = "Auto-corrélations de la série AirPassengers")

#5 Tracer sur un même graphique les évolutions mensuel pour chaque année
#Récupérer la courbe correspondant à la première année (1949)
cp <- window(serie, start = c(1949, 1), end = c(1949, 12))
v <- as.numeric(cp)

#Tracer la première courbe
plot(1:12, v, type = "l", 
     xlim = c(0, 13), ylim = c(100, 700), 
     main = "Évolutions mensuelles pour chaque année (AirPassengers)", 
     xlab = "Mois", 
     ylab = "Nombre de passagers (en milliers)")

#Ajouter les courbes des années suivantes
for (i in 1950:1960) {
  cp <- window(serie, start = c(i, 1), end = c(i, 12))
  v <- as.numeric(cp)
  lines(1:12, v)
}

#6 Tracer l’évolution annuelle du nombre de passagers

v <- c()
for (i in 1949:1960) {
  cp <- window(serie, start = c(i, 1), end = c(i, 12))
  v <- c(v, sum(cp))
}

plot(1:12, v, type = "l", 
     main = "Évolution annuelle du nombre de passagers (AirPassengers)", 
     xlab = "Années", 
     ylab = "Nombre total de passagers (en milliers)", 
     xaxt = "n", 
     col = "darkgreen", 
     lwd = 2)

axis(1, at = 1:12, labels = 1949:1960)

#7
print("La série présente une tendance croissante marquée et une saisonnalité forte.")

