#Exercice 10

temps_retard <- c(5, 7, 12, 1, 5, 9, 4, 0, 0, 0, 14, 4, 22, 2, 6, 10, 5)
#1 Calcul de la moynne, de l etendue, de la variance et de l'ecart-type
moyenne <- mean(temps_retard)
etendue <- max(temps_retard) - min(temps_retard)
variance <- var(temps_retard)
ecart_type <- sd(temps_retard)

print(paste("Moyenne :", moyenne))
print(paste("Étendue :", etendue))
print(paste("Variance :", variance))
print(paste("Écart-type :", ecart_type))

#2 Calcul des quantiles et de l'écart interquantile
quantiles <- quantile(temps_retard)
ecart_interquantile <- IQR(temps_retard)

print("Quantiles :")
print(quantiles)
print(paste("Écart interquantile :", ecart_interquantile))

# 3Calcul du 3ième décile
troisieme_decile <- quantile(temps_retard, probs = 0.3)
print(paste("Troisième décile :", troisieme_decile))

# 4boxplot
boxplot(temps_retard, 
        main = "Boxplot des temps de retard", 
        ylab = "Temps (minutes)", 
        col = "blue")

# 5 Histogramme avec des classes rasionnable
classes <- seq(0, max(temps_retard) + 5, by = 5)  # Classes par intervalles de 5 minutes
hist(temps_retard, breaks = classes, 
     main = "Histogramme des temps de retard", 
     xlab = "Temps (minutes)", 
     ylab = "Effectifs", 
     col = "green", 
     right = FALSE)

#6
Q1 <- quantiles[2]
Q3 <- quantiles[4]
borne_inf <- Q1 - 1.5 * (Q3 - Q1)
borne_sup <- Q3 + 1.5 * (Q3 - Q1)

valeurs_aberrantes <- temps_retard[temps_retard < borne_inf | temps_retard > borne_sup]
print("Valeurs aberrantes détectées :")
print(valeurs_aberrantes)
