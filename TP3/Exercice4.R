#Exercice4:

library(datasets)

#1
AP.hw = HoltWinters(AirPassengers)
plot(AP.hw, main = "AirPassenger HW")

#2
plot(AirPassengers, main = "AirPassenger et serielisse")
lines(fitted(AP.hw)[, 1], col = "red", lwd = 2)

#3
prevision_AP=predict(AP.hw, 12)
cat("Prévisions AirPassenger 12 mois suivant", prevision_AP, "\n")

#4
plot(AirPassengers, main="AirPassenger serie lissafhge et prevision 1961")
lines(fitted(AP.hw)[, 1], col = "red", lwd = 2)
lines(prevision_AP, col = "blue", lwd = 2)

#5

Lake.hw = HoltWinters(LakeHuron,gamma=FALSE)
plot(Lake.hw, main = "LakeHuron HW")

plot(LakeHuron, main = "LakeHuron et serielisse")
lines(fitted(Lake.hw)[, 1], col = "red", lwd = 2)

prevision_Lake = predict(Lake.hw, 12)
cat("Prévisions LakeHuron 12 mois suivant", prevision_Lake, "\n")

plot(LakeHuron, main = "LakeHuron serie lissafhge et prevision")
lines(fitted(Lake.hw)[, 1], col = "red", lwd = 2)
lines(prevision_Lake, col = "blue", lwd = 2)





