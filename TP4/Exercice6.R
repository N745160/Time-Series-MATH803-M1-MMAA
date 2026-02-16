#Exercice6:

mod = list(ar = c(1, -0.25), ma = -1)

x = arima.sim(model = mod, n = 1000, rand.gen = rnorm)
ar = arima(x, order = c(2, 0, 1))

tsdiag(ar)
Box.test(ar$residuals, lag = 10, type = "Box-Pierce")
Box.test(ar$residuals, lag = 10, type = "Ljung-Box")

