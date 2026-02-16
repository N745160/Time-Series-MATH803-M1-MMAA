#Exercice1:

Lissage = function(beta, X) {
  T = length(X)
  L = rep(NA, T)
  L[1] = X[1]
  for (t in 2:T) {
    L[t] = beta * L[t - 1] + (1 - beta) * X[t]
  }
  return(L)
}

library(datasets)
X = as.numeric(Nile)
plot(X, type = "l")
lines(Lissage(0.2, X), col = "red")

erreur = function(L, X) {
  T = length(X)
  erreur = rep(NA, T)
  erreur[1] = 0
  for (t in 2:T) {
    erreur[t] = X[t] - L[t - 1]
  }
  return(sum(erreur^2))
}

#1


optim = function(X) {
  beta = seq(0, 1, 0.01)      
  n = length(beta)             
  E = rep(0, n)               
  
  for (i in 1:n) {
    L = Lissage(beta[i], X)   
    E[i] = erreur(L, X)        
  }
  
  indice = which(E == min(E))
  return(beta[indice])        
}


beta_optim = optim(X)

#2

Lissage2 = function(beta, X) {
  T =length(X)
  a = rep(NA, T)
  b = rep(NA, T)  
  L = rep(NA, T)
  
  a[1]= 0
  b[1] = X[1]
  L[1] = a[1] + b[1]
  
  for (t in 2:T) {
    b[t] = beta^2 * (a[t - 1]+ b[t - 1]) + (1 -beta^2) * X[t]
    a[t] = ((1-beta) / (1 + beta))* (b[t] - b[t - 1])+ (1 - ((1-beta) / (1 + beta))) * a[t - 1]
    L[t]= a[t] + b[t]
  }
  return(L)
}

#3

plot(X, type = "l", main = "Lissage expo double beta=0.4", col = "black")
lines(Lissage2(0.4, X), col = "green")

#4

optim2= function(X) {
  beta = seq(0, 1, 0.01)  
  n = length(beta)           
  E = rep(0, n)           
  
  for (i in 1:n) {
    L = Lissage2(beta[i], X)
    E[i] = sum((X - L)^2)   
  }
  
  indice = which(E == min(E))
  return(beta[indice])      
}


beta_optim_double = optim2(X)

#graphe
plot(X, type = "l", main = paste("Lissage exponentiel double (beta optimal =", beta_optim_double, ")"), col = "black")
lines(Lissage2(beta_optim_double, X), col = "blue")
  
#5
LissageHW= function(alpha, beta, X) {
  T =length(X)
  a = rep(NA, T)  
  b = rep(NA, T)
  L = rep(NA, T)
  
  a[1] = 0
  b[1] = X[1]
  L[1] = a[1] + b[1]
  
  for (t in 2:T) {
    b[t] = (1 - alpha) * (a[t - 1] + b[t - 1]) + alpha * X[t]
    a[t] = (1 - beta) * a[t - 1] + beta * (b[t] - b[t - 1])
    L[t] = a[t] + b[t]
  }
  return(L)
}

#6
plot(X, type = "l", main = "Lissage Holt-Winters alpha=0.2 beta=0.4", col = "black")
lines(LissageHW(0.2, 0.4, X), col = "black")

#7

optimHW = function(X) {
  alpha = seq(0.01, 0.99, 0.05)  
  beta =seq(0.01, 0.99, 0.05)  
  E=matrix(NA, length(alpha), length(beta))
  
  for (i in 1:length(alpha)) {
    for (j in 1:length(beta)) {
      L=LissageHW(alpha[i], beta[j], X)
      E[i, j] = sum((X - L)^2)  
    }
  }
  
  indice = which(E == min(E), arr.ind = TRUE)
  return(list(alpha_opt = alpha[indice[1]], beta_opt = beta[indice[2]]))
}


result_HW = optimHW(X)

plot(X, type = "l", main = paste("HW optim alpha=", result_HW$alpha_opt, " beta=", result_HW$beta_opt), col = "black")
lines(LissageHW(result_HW$alpha_opt, result_HW$beta_opt, X), col = "orange")


#8

beta=0.4

Lissage_simple = LissageHW(1 -beta, 0,X)
Lissage_double =LissageHW(1 - beta^2, (1 -beta) /(1+ beta), X)

plot(X, type = "l", main = paste("Lissage simple et double"),
     col = "black", ylab = "Valeurs", xlab = "Temps", lwd = 2)
lines(Lissage_simple, col = "red", lwd = 2)
lines(Lissage_double, col = "blue", lwd = 2)

