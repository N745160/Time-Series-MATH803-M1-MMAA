#Exercice 3:

#1 
mod1= list(ar= c(0.9, -0.8), ma= -0.7)
x1= arima.sim(model = mod1, n = 10000, rand.gen=rnorm)
plot.ts(x1, main = "1")
mean(x1)
acf(x1)
acf(x1, type = "partial")

#commentaire: acf > decroit oscille
#acf partiel : décroît
#

#2
mod2= list(ar =0.5, ma= -0.55)
x2= arima.sim(model = mod2, n =10000, rand.gen=rnorm)
plot.ts(x2, main = "2")
mean(x2)
acf(x2)
acf(x2, type = "partial")

#commentaire: 

#3
mod3= list(ar =0.1, ma=-0.8)
x3= arima.sim(model = mod3, n = 10000, rand.gen = rnorm)
plot.ts(x3, main = "3")
mean(x3)
acf(x3)
acf(x3, type = "partial")
