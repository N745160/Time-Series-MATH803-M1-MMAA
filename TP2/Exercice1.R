# Exercice 1:

X <- c(1, 0, 5, 2, 0, 2, 3, 7, 4, 1, 4, 4, 10, 2, 2, 5, 6, 11, 3, 4)

X <- ts(X, start=1, frequency=5)

ts.plot(X)

filt <- c(1/5, 1/5, 1/5 , 1/5, 1/5)

Z <- filter(X, filter=filt)

Z <- ts(Z, start=1, frequency=5)

ts.plot(X, Z)

#4

X_corrige <- X - Z

X_corrige <- ts(X_corrige, start=1, frequency=5)

ts.plot(X_corrige, col="purple", main="Série corrigée",
        xlab="Temps", ylab="X_corr")
grid()

#5

coeff_saisonniers <- tapply(X_corrige, cycle(X_corrige), mean, na.rm=TRUE)

print(coeff_saisonniers)

#6

X_CVS <- X - coeff_saisonniers[cycle(X)]

X_CVS <- ts(X_CVS, start=1, frequency=5)

ts.plot(X_CVS, col="green", main="Série corrigée des variations saisonniers",
        xlab="Temps", ylab="X_CVS")
grid()

#7

CVS <- as.numeric(X_CVS)

y <- time(CVS)

tendance <- lm(CVS ~ y)

a <- coef(tendance)[2] 
b <- coef(tendance)[1]

tendance <- a * y + b

ts.plot(CVS, col="green", main="Série corrigée avec droite de tendance",
        xlab="Temps", ylab="Absences CVS")
lines(y, tendance, col="red", lwd=2)
legend("topleft", legend=c("Série corrigée", "Tendance linéaire"), col=c("green", "red"), lwd=2)

#8

X1 <- rep(1, 5)
for(i in 1:5) {
  X1[i] <- b + a * (as.vector(y)[length(y)] + i / 5) + coeff_saisonniers[i]
}


X2 <- c(as.vector(X), X1)
X2 <- as.ts(X2)
X2 <- ts(X2, start=1, frequency=5)

ts.plot(X2)

print(X2)

#9

res <- X_CVS - tendance

res <- res / sd(res)

ts.plot(res)

hist(res)

qqnorm(res)

shapiro.test(res)

acf(res, main="Autocorrélation des résidus")

#10

decomp <- decompose(X, type="additive")

plot(decomp)
