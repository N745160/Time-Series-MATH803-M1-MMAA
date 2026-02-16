#Exercice 4:

#
mod=list(ar= c(0.9, -0.8))

#cas n=100
x1= arima.sim(model = mod, n = 100, rand.gen = rnorm)
plot.ts(x1, main = "cas n=100")
acf(x1)
pacf(x1)

ar1= ar(x1)
ar1$order   
ar1$ar      
ar1$x.mean  
ar1$var.pred

shapiro.test(ar1$resid)
Box.test(ar1$resid, type = "Box-Pierce")

#cas n=1000
mod2=list(ar= c(0.9, -0.8))
x2= arima.sim(model = mod2, n = 1000, rand.gen = rnorm)
plot.ts(x2, main= "cas n=1000")
acf(x2)
pacf(x2)

ar2= ar(x2)
ar2$order
ar2$ar
ar2$x.mean
ar2$var.pred

shapiro.test(ar2$resid)
Box.test(ar2$resid, type = "Box-Pierce")

