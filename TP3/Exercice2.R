#Exercice 2:

set.seed(123)

#1
T=100
t= 1:T
eps1=rnorm(T, mean = 0, sd = 1)
eps2= rnorm(T, mean = 0, sd = 1)
eps3= rnorm(T, mean = 0, sd = 1)

X1 =t + eps1
X2 = 10 * cos(pi * t / 6) + eps2
X3= t + 10 * cos(pi * t / 6) + eps3

plot(X1,type= "l", main= "Série X1", col = "blue")
plot(X2, type = "l", main= "Série X2", col = "green")
plot(X3,type = "l", main = "Série X3", col = "red")

#2
#simple
Lissage= function(beta, X) {
  T = length(X)
  L= rep(NA, T)
  L[1]= X[1]
  for (t in 2:T) {
    L[t] =beta *L[t - 1] + (1 - beta) * X[t]
  }
  return(L)
}

#double
Lissage2 = function(beta, X) {
  T = length(X)
  a = rep(NA, T)
  b = rep(NA, T)
  L = rep(NA, T)
  a[1] = 0
  b[1] = X[1]
  L[1] = a[1] + b[1]
  
  for (t in 2:T) {
    b[t] = beta^2 * (a[t - 1] + b[t - 1]) + (1 - beta^2) * X[t]
    a[t] = ((beta) / (1 + beta)) * (b[t] - b[t - 1]) + (1 - ((1 - beta) / (1 + beta))) * a[t - 1]
    L[t] = a[t] + b[t]
  }
  return(L)
}

cos(pi * t / 6) + eps2
X3 = t + 10 * cos(pi * t / 6) + eps3

plot(X1, type = "l", main = "Série X1 - Tendance", col = "blue")
plot(X2, type = "l", main = "Série X2 - Saisonnière", col = "green")
plot(X3, type = "l", main = "Série X3 - Tendance + Saisonnière", col = "red")

#2


#Lissage simple
Lissage = function(beta, X) {
  T = length(X)
  L = rep(NA, T)
  L[1] = X[1]
  for (t in 2:T) {
    L[t] = beta * L[t - 1] + (1 - beta) * X[t]
  }
  return(L)
}

#Lissage double

Lissage2 = function(beta, X) {
  T = length(X)
  a = rep(NA, T)
  b = rep(NA, T)
  L = rep(NA, T)
  a[1] = 0
  b[1] = X[1]
  L[1] = a[1] + b[1]
  
  for (t in 2:T) {
    b[t] = beta^2 * (a[t - 1] + b[t - 1]) + (1 - beta^2) * X[t]
    a[t] = ((1-beta) / (1 + beta)) * (b[t] - b[t - 1]) + (1 - ((1 - beta) / (1 + beta))) * a[t - 1]
    L[t] = a[t] + b[t]
  }
  return(L)
}


# Série X1 Lissage simple
plot(X1, type = "l", main = "X1 Lissage simple beta=0.2", col = "black")
lines(Lissage(0.2, X1), col = "red", lwd = 2)

plot(X1, type = "l", main = "X1 Lissage simple beta=0.5", col = "black")
lines(Lissage(0.5, X1), col = "blue", lwd = 2)

plot(X1, type = "l", main = "X1 Lissage simple beta=0.8", col = "black")
lines(Lissage(0.8, X1), col = "green", lwd = 2)


#Serie X2 Lissage double
plot(X2, type = "l", main = "X2 Lissage double beta=0.2", col = "black")
lines(Lissage2(0.2, X2), col = "red", lwd = 2)

plot(X2, type = "l", main = "X2 Lissage double beta=0.5", col = "black")
lines(Lissage2(0.5, X2), col = "blue", lwd = 2)

plot(X2, type = "l", main = "X2 Lissage double beta=0.8", col = "black")
lines(Lissage2(0.8, X2), col = "green", lwd = 2)

#Serie X3 Lisssage double
plot(X3, type = "l", main = "X3 Lissage double beta=0.2", col = "black")
lines(Lissage2(0.2, X3), col = "red", lwd = 2)

plot(X3, type = "l", main = "X3 Lissage double beta=0.5", col = "black")
lines(Lissage2(0.5, X3), col = "blue", lwd = 2)

plot(X3, type = "l", main = "X3 Lissage double beta=0.8", col = "black")
lines(Lissage2(0.8, X3), col = "green", lwd = 2)

#3
calcul_erreur = function(X, L) {
  return(sum((X - L)^2))
}

beta_optimal = function(X, type = "simple") {
  betas = c(0.2, 0.5, 0.8)
  erreurs = rep(NA, length(betas))
  
  for (i in 1:length(betas)) {
    if (type == "simple") {
      L = Lissage(betas[i], X)
    } else if (type == "double") {
      L = Lissage2(betas[i], X)
    }
    erreurs[i] = calcul_erreur(X, L)
  }
  
  indice_optimal = which.min(erreurs)
  return(betas[indice_optimal])
}


beta_opt_X1= beta_optimal(X1, "simple")
beta_opt_X2= beta_optimal(X2, "double")
beta_opt_X3 = beta_optimal(X3, "double")

#4


set.seed(123)

#1
T=100
t= 1:T
eps1=rnorm(T, mean = 0, sd = 10)
eps2= rnorm(T, mean = 0, sd = 10)
eps3= rnorm(T, mean = 0, sd = 10)

X1 =t + eps1
X2 = 10 * cos(pi * t / 6) + eps2
X3= t + 10 * cos(pi * t / 6) + eps3

plot(X1,type= "l", main= "Série X1", col = "blue")
plot(X2, type = "l", main= "Série X2", col = "green")
plot(X3,type = "l", main = "Série X3", col = "red")

#2
#simple
Lissage= function(beta, X) {
  T = length(X)
  L= rep(NA, T)
  L[1]= X[1]
  for (t in 2:T) {
    L[t] =beta *L[t - 1] + (1 - beta) * X[t]
  }
  return(L)
}

#double
Lissage2 = function(beta, X) {
  T = length(X)
  a = rep(NA, T)
  b = rep(NA, T)
  L = rep(NA, T)
  a[1] = 0
  b[1] = X[1]
  L[1] = a[1] + b[1]
  
  for (t in 2:T) {
    b[t] = beta^2 * (a[t - 1] + b[t - 1]) + (1 - beta^2) * X[t]
    a[t] = ((beta) / (1 + beta)) * (b[t] - b[t - 1]) + (1 - ((1 - beta) / (1 + beta))) * a[t - 1]
    L[t] = a[t] + b[t]
  }
  return(L)
}

cos(pi * t / 6) + eps2
X3 = t + 10 * cos(pi * t / 6) + eps3

plot(X1, type = "l", main = "Série X1 - Tendance", col = "blue")
plot(X2, type = "l", main = "Série X2 - Saisonnière", col = "green")
plot(X3, type = "l", main = "Série X3 - Tendance + Saisonnière", col = "red")

#2


#Lissage simple
Lissage = function(beta, X) {
  T = length(X)
  L = rep(NA, T)
  L[1] = X[1]
  for (t in 2:T) {
    L[t] = beta * L[t - 1] + (1 - beta) * X[t]
  }
  return(L)
}

#Lissage double

Lissage2 = function(beta, X) {
  T = length(X)
  a = rep(NA, T)
  b = rep(NA, T)
  L = rep(NA, T)
  a[1] = 0
  b[1] = X[1]
  L[1] = a[1] + b[1]
  
  for (t in 2:T) {
    b[t] = beta^2 * (a[t - 1] + b[t - 1]) + (1 - beta^2) * X[t]
    a[t] = ((1-beta) / (1 + beta)) * (b[t] - b[t - 1]) + (1 - ((1 - beta) / (1 + beta))) * a[t - 1]
    L[t] = a[t] + b[t]
  }
  return(L)
}


# Série X1 Lissage simple
plot(X1, type = "l", main = "X1 Lissage simple beta=0.2", col = "black")
lines(Lissage(0.2, X1), col = "red", lwd = 2)

plot(X1, type = "l", main = "X1 Lissage simple beta=0.5", col = "black")
lines(Lissage(0.5, X1), col = "blue", lwd = 2)

plot(X1, type = "l", main = "X1 Lissage simple beta=0.8", col = "black")
lines(Lissage(0.8, X1), col = "green", lwd = 2)


#Serie X2 Lissage double
plot(X2, type = "l", main = "X2 Lissage double beta=0.2", col = "black")
lines(Lissage2(0.2, X2), col = "red", lwd = 2)

plot(X2, type = "l", main = "X2 Lissage double beta=0.5", col = "black")
lines(Lissage2(0.5, X2), col = "blue", lwd = 2)

plot(X2, type = "l", main = "X2 Lissage double beta=0.8", col = "black")
lines(Lissage2(0.8, X2), col = "green", lwd = 2)

#Serie X3 Lisssage double
plot(X3, type = "l", main = "X3 Lissage double beta=0.2", col = "black")
lines(Lissage2(0.2, X3), col = "red", lwd = 2)

plot(X3, type = "l", main = "X3 Lissage double beta=0.5", col = "black")
lines(Lissage2(0.5, X3), col = "blue", lwd = 2)

plot(X3, type = "l", main = "X3 Lissage double beta=0.8", col = "black")
lines(Lissage2(0.8, X3), col = "green", lwd = 2)

#3
calcul_erreur = function(X, L) {
  return(sum((X - L)^2))
}

beta_optimal = function(X, type = "simple") {
  betas = c(0.2, 0.5, 0.8)
  erreurs = rep(NA, length(betas))
  
  for (i in 1:length(betas)) {
    if (type == "simple") {
      L = Lissage(betas[i], X)
    } else if (type == "double") {
      L = Lissage2(betas[i], X)
    }
    erreurs[i] = calcul_erreur(X, L)
  }
  
  indice_optimal = which.min(erreurs)
  return(betas[indice_optimal])
}


beta_opt_X1= beta_optimal(X1, "simple")
beta_opt_X2= beta_optimal(X2, "double")
beta_opt_X3 = beta_optimal(X3, "double")






