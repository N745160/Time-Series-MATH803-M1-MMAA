#Exercice 8

#1 Simuler un bruit blanc gaussien de taille 100
set.seed(100)
bruit_blanc <- rnorm(100, mean = 0, sd = 1)

#Représenter graphiquement le bruit blanc
plot(bruit_blanc, type = "l", 
     main = "Bruit blanc gaussien", 
     xlab = "Temps", 
     ylab = "Valeur")

#2 fonction d'auto-corrélation
acf(bruit_blanc, main = "Auto-corrélation du bruit blanc")

#3 Observer la variabilité
bruit_blanc_long <- rnorm(500, mean = 0, sd = 1)
plot(bruit_blanc_long, type = "l", 
     main = "Bruit blanc gaussien de taille 500", 
     xlab = "Temps", 
     ylab = "Valeur")
acf(bruit_blanc_long, main = "Auto-corrélation du bruit blanc (taille 500)")

#4 Simuler une série X(t)
temps <- 1:100
epsilon <- rnorm(100, mean = 0, sd = 1)
serie_1 <- 0.5 * temps + 2 * epsilon
#5
plot(temps, serie_1, type = "l", 
     main = "Série X(t) = 0.5t + 2εt", 
     xlab = "Temps", 
     ylab = "Valeur")

#6 Simuler une série X(t) = 0.5t + 2εt + 10cos(0.1πt)
serie_2 <- 0.5 * temps + 2 * epsilon + 10 * cos(0.1 * pi * temps)

plot(temps, serie_2, type = "l", 
     main = "Série X(t) = 0.5t + 2εt + 10cos(0.1πt)", 
     xlab = "Temps", 
     ylab = "Valeur")
