#Exercice1
#1
mod1= list(ma= -1/3)
x1 =arima.sim(model = mod1, n = 100, rand.gen = rnorm)
plot.ts(x1, main = "1")

#2
mod2= list(ar = c(4/15, -1/15))
x2= arima.sim(model = mod2, n = 100, rand.gen = rnorm)
plot.ts(x2, main = "2")

# 3
#MA -- > Xt=nt +0.5*nt-1 -0.4*nt-2 + 0.2*nt-3
mod3 =list(ma = c(0.5, -0.4, 0.2))
x3 =arima.sim(model= mod3, n = 100, rand.gen = rnorm)
plot.ts(x3, main = "3")

#4
#ARMA-->Xt =0.6*Xt-1 -0.2*Xt-2 +nt + 0.5*nt-1 - 0.3*nt-2
mod4 =list(ar = c(0.6, -0.2), ma = c(0.5, -0.3))
x4=arima.sim(model = mod4, n = 100, rand.gen = rnorm)
plot.ts(x4, main = "4")







