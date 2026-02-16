#Exercice 7:
#1)
mod= list(ar = c(1, -0.5, 1/3))
x = arima.sim(model = mod, n = 105)

#2)
x_e= x[1:100]
ar =arima(x_e, order = c(3, 0, 0))

#3)
pred =predict(ar, n.ahead = 5)
print(pred)

#4) 
m= 1000
errors=matrix(NA, nrow = m, ncol = 5)

for (i in 1:m) {
  xsim = arima.sim(model = mod, n = 105)
  fit = arima(xsim[1:100], order = c(3, 0, 0))
  pred_i = predict(fit, n.ahead = 5)$pred
  true_i = xsim[101:105]
  errors[i, ] = true_i - pred_i
}

print(colMeans(errors))     
print(apply(errors, 2, var))

#5)

mse = colMeans(errors^2)
print(round(mse, 4))


#6)

m = 5000
errors2 = matrix(NA, nrow = m, ncol = 5)

for (i in 1:m) {
  xsim = arima.sim(model = mod, n = 105)
  fit = arima(xsim[1:100], order = c(3, 0, 0))
  pred_i = predict(fit, n.ahead = 5)$pred
  true_i = xsim[101:105]
  errors2[i, ] = true_i - pred_i
}

biais2 = colMeans(errors2)
variance2 = apply(errors2, 2, var)

print(biais2, 4)
print(variance2, 4)

