#Exercice 4

#1
t <- 1:51
periode <- 3
bruit <- rnorm(51, mean=0, sd=4)
Y <- 0.1*t^2 + t + 1 + 20*cos(2*pi*t/periode) + bruit 

Y <- ts(Y, start=1, frequency=periode)

ts.plot(Y, col="blue", main="Y", xlab="Temps", ylab="Valeurs")

#2

Z <- 0.1*t^2 + t + 1
S <- 20*cos(2*pi*t/periode)

ts.plot(Y, col="blue", main="Tendance et saisonnalité", xlab="Temps", ylab="Valeurs")
lines(Z, col="red", lwd=2)
lines(S, col="green", lwd=2)

#
filt <- c(1/3, 1/3, 1/3)
Y_filtre <- filter(Y, filter=filt)
S <- Y - Y_filtre
coeff_saisonniers <- tapply(S, cycle(S), mean, na.rm=TRUE)

#Calcul de série corrigé des variations saisonnières
Y_CVS <- Y - coeff_saisonniers[cycle(Y)]

y_time <- time(Y_CVS)
tendance_lm <- lm(Y_CVS ~ y_time)

