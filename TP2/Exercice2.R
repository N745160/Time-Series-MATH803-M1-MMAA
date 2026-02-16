#Exercice 2:

#Installation package
if (!require(timeSeriesDataSets)) install.packages("timeSeriesDataSets", dependencies=TRUE)
library(timeSeriesDataSets)

#Charger la série
data("qauselec_ts", package="timeSeriesDataSets")

X <- qauselec_ts
print(X)

X <- ts(qauselec_ts, start=1959, frequency=4)

#Graphe
ts.plot(X, col="blue", main="Production d'électricité en Australie (1959-2009)",
        xlab="Années", ylab="Production")
grid()


#filtre
filt <- c(1/8, 1/4, 1/4, 1/4, 1/8)

#Appli du filtre
Z <- filter(X, filter=filt)

#Transformation en ST
Z <- ts(Z, start=1959, frequency=4)


ts.plot(X, col="blue", main="Courbe donne et MM",
        xlab="Années", ylab="Production")
lines(Z, col="red", lwd=2)

#Calcul de la Serie CV de la tendance
X_corrige <- X - Z

#Transformation en ST
X_corrige <- ts(X_corrige, start=1959, frequency=4)


ts.plot(X_corrige, col="black", main="Série corrigée de la tendance",
        xlab="Années", ylab="Production")


#Calcul des coefficients saisonniers
coeff_saisonniers <- tapply(X_corrige, cycle(X_corrige), mean, na.rm=TRUE)

print(coeff_saisonniers)


#Série corrigée des variations saisonni
X_CVS <- X - coeff_saisonniers[cycle(X)]

X_CVS <- ts(X_CVS, start=1959, frequency=4)

ts.plot(X_CVS, col="green", main="Série corrigée des variations saisonnières",
        xlab="Années", ylab="Production ajustée")
grid()



#Tendance
if (!inherits(CVS, "ts")) {
  CVS <- ts(CVS, start=1959, frequency=4)
}

y <- time(CVS)
CVS <- as.numeric(CVS)
tendance <- lm(CVS ~ y)

ts.plot(CVS, col="green", main="Série corrigée avec droite de tendance",
        xlab="Années", ylab="Production ajustée")
abline(tendance, col="red", lwd=2)

# Ajouter la légende
legend("topleft", legend=c("Série corrigée", "Tendance linéaire"), col=c("green", "red"), lwd=2)



#Prévision
X1 <- rep(1, 4)
for(i in 1:4) {
  X1[i] <- b + a * (as.vector(y)[length(y)] + i / 4) + coeff_saisonniers[i]
}

X2 <- c(as.vector(X), X1)
X2 <- ts(X2, start=1959, frequency=4)

ts.plot(X2, col="blue", main="Série avec prévisions",
        xlab="Années", ylab="Production prévue")
print(X2)


res <- CVS - y

res <- res / sd(res)

ts.plot(res)

hist(res)

qqnorm(res)

shapiro.test(res)

acf(res, main="Autocorrélation des résidus")

#Décomposition de la série
decomp <- decompose(X, type="additive")
plot(decomp)

