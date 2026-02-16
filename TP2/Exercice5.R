#Exercice 5:

#1
t <- seq(2020.25, 2024, by=0.25)  
periode <- 4
bruit <- rnorm(length(t), mean=0, sd=5) 
a <- 0.02  
b <- 0.5   
c <- 10   

tendance <- a * t^2 + b * t + c  
saisonnalite <- 5 * cos(2 * pi * t / periode) 

Y <- tendance + saisonnalite + bruit

Y <- ts(Y, start=c(2020, 2), frequency=4)

ts.plot(Y, col="blue", main="Y", xlab="Années", ylab="Valeurs")

#2

Y_sous_serie <- window(Y, start=c(2021,1), end=c(2023,4))

#3

plot(Y_sous_serie, col="blue", xlab="Trimestres", ylab="Valeurs")



