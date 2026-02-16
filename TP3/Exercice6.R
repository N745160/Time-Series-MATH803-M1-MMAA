#Exercice6:

library(datasets)

#1
US = uspop
plot(US, type = "b")
t = seq(1, 19, 1)
t2 = t^2
reg = lm(US ~ t + t2)
summary(reg)

y = fitted(reg)
plot(t, as.vector(US))
lines(t, y, col = "red", lwd = 2)

#2
pred_1980=predict(reg, newdata=data.frame(t = 20, t2=20^2))
cat("prediction 1980:", pred_1980, "\n")

acf(residuals(reg))

#3
Lissage = function(beta, X) {
  T = length(X)
  L = rep(NA, T)
  L[1] = X[1]
  for (t in 2:T) {
    L[t] = beta * L[t - 1] + (1 - beta) * X[t]
  }
  return(L)
}

lissage= Lissage(0.4, as.vector(US))
plot(t,as.vector(US))
lines(t,lissage, col="blue",lwd=2)








