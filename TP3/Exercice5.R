#Exercice5:

library(datasets)

#1
plot(co2, main = "Concentration en CO2", col = "blue")

#2
co2.hw = HoltWinters(co2)
plot(co2.hw, main = "CO2 - Holt-Winters")

coefficients_co2 = co2.hw$coefficients
cat("Coefficients du modèle CO2 :", coefficients_co2, "\n")

#3
co2_train = window(co2, end = c(1989, 12))
co2_test = window(co2, start = c(1990, 1))

co2_train.hw = HoltWinters(co2_train)
prevision_co2 = predict(co2_train.hw, n.ahead = length(co2_test))

plot(co2, main = "CO2 - Lissage et prévisions 1990-1997", col = "black")
lines(fitted(co2_train.hw)[, 1], col = "red", lwd = 2)
lines(prevision_co2, col = "blue", lwd = 2)

#4
co2_full.hw = HoltWinters(co2)
prevision_2007 = predict(co2_full.hw, n.ahead = 120)

plot(co2, main = "CO2 - Prévisions 1997-2007", col = "black")
lines(fitted(co2_full.hw)[, 1], col = "red", lwd = 2)
lines(prevision_2007, col = "green", lwd = 2)
