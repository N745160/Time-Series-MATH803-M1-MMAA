#Exercice2

#1
#a)
mod1= list(ma=-0.8)
x1= arima.sim(model= mod1, n= 10000, rand.gen=rnorm)
plot.ts(x1, main= "1")
#b)
mean(x1)
#c)
acf(x1)
acf(x1, type = "partial")

#2
mod2= list(ar= 0.8)
x2= arima.sim(model = mod2, n = 10000,rand.gen=rnorm)
plot.ts(x2, main="2")
mean(x2)
acf(x2)
acf(x2, type= "partial")

#3
mod3 =list(ar= c(0.9, -0.8))
x3=arima.sim(model =mod3, n= 10000, rand.gen= rnorm)
plot.ts(x3, main= "3")
mean(x3)
acf(x3)
acf(x3,type= "partial")

#4
mod4 = list(ma = c(-0.8, -0.4, -0.9))
x4 =arima.sim(model=mod4, n = 10000, rand.gen = rnorm)
plot.ts(x4, main = "4")
mean(x4)
acf(x4)
acf(x4, type = "partiel")

