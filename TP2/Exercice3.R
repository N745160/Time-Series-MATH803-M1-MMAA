#Exercice 3

#1  Charger la série
CAC <- EuStockMarkets[,3]

X <- log(CAC)

ts.plot(X, col="blue", main="Évolution de X",
        xlab="Temps", ylab="Log(CAC40)")

#2
rcac <- diff(X)

ts.plot(rcac, col="red", main="Rendements",
        xlab="Temps", ylab="Rendements")

#3

hist(rcac, prob=TRUE)

lines(density(rcac),lwd=2, col="red")

abs <- seq(min(rcac), max(rcac), length=100)
ord <- dnorm(abs, mean(rcac), sd(rcac))
lines(abs, ord, col=4, lwd=2)

#4
qqnorm(rcac, main="QQ rendements")
qqline(rcac, col="red", lwd=2)

#5
ks.test(rcac, "pnorm", mean(rcac), sd(rcac))
shapiro.test(rcac)


#6
acf(rcac, main="Autocorrélation rendement")
Box.test(rcac, type="Box-Pierce")

#7


