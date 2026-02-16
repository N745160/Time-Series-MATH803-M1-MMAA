#Exercice5
#1)a)
mod1= list(ma = -0.25)
x1 = arima.sim(model = mod1, n = 100, rand.gen = rnorm)
plot.ts(x1, main= "1")

#b)
arima(x1, order = c(0, 0, 1))

#c)
x1b= arima.sim(model = mod1, n = 1000, rand.gen = rnorm)
arima(x1b, order = c(0, 0, 1))

#2)a)
mod2= list(ma = -4)
x2 = arima.sim(model = mod2, n = 1000, rand.gen = rnorm)
plot.ts(x2, main = "2a")

#b)
arima(x2, order = c(0, 0, 1))

#c)
#Var(Xt)=

#3)a)
mod3 = list(ar = c(1, -0.25), ma = -1)
x3 = arima.sim(model = mod3, n = 1000, rand.gen = rnorm)
plot.ts(x3, main = "3a")

#b)
arima(x3, order = c(2, 0, 1))


