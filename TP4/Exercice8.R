# Exercice8:

#AirLineData

serie = scan("airlinedata.dat")
plot.ts(serie)

lserie = log(serie)
plot.ts(lserie)

acf(lserie)

mserie = diff(lserie)
plot.ts(mserie)

acf(mserie, lag.max = 50)

dserie = diff(mserie, lag = 12)
plot.ts(dserie)

install.packages("tseries")
library(tseries)

kpss.test(dserie)

acf(dserie)

pacf(dserie)

m1 = arima(dserie, order = c(1,0,1))
m2 = arima(dserie, order = c(1,0,0))
m3 = arima(dserie, order = c(0,0,1))
print(m1)
print(m2)
print(m3)


x3 = arima(dserie, order = c(0,0,1))
acf(x3$residuals)
Box.test(x3$residuals, lag = 10, type = "Ljung-Box")
Box.test(x3$residuals, lag = 10, type = "Box-Pierce")


shapiro.test(x3$residuals)


T = length(dserie)
temps = 1:T
x.arima.prev = arima(dserie[1:(T-10)], order = c(0,0,1))
dserie.prev = predict(x.arima.prev, n.ahead = 10)
print(dserie.prev)
prev.ts = ts(c(dserie[1:(T-10)], dserie.prev$pred), start = 1, frequency = 1)
plot(temps, dserie, type = "l")
lines(temps[(T-10):T], prev.ts[(T-10):T], col = "red")
lines(temps[(T-10):T], prev.ts[(T-10):T] - 1.96 * c(0, dserie.prev$se), lty = 2)
lines(temps[(T-10):T], prev.ts[(T-10):T] + 1.96 * c(0, dserie.prev$se), lty = 2)




#Serie1

#1

serie1=scan("serie1.dat")
plot.ts(serie1, main = "Série 1")

#2
#la serie n'est pas stationnaire
#donc elle n’est pas modelisable par un ARMA stationaire

#3)

dserie1 = diff(serie1)
plot.ts(dserie1, main = "Diff de serie")

#4

acf(dserie1, main = "acf de la serie diff")
pacf(dserie1, main = "pacf de la serie diff")


#5

ar1=arima(dserie1, order = c(0, 0, 1))
ar2= arima(dserie1, order = c(0, 0, 2))
ar1
ar2

#6)

acf(resid(ar2), main ="acf residu")
Box.test(resid(ar2), lag= 10, type="Ljung-Box")
Box.test(resid(ar2), lag= 10, type="Box-Pierce")
shapiro.test(resid(ar2))

#7)



#8)
#Serie2

serie2=scan("serie2.dat")
plot.ts(serie2, main = "Serie 2")
dserie2 = diff(serie2)
plot.ts(dserie2, main = "Diff de serie 2")
acf(dserie2, main = "acf diff serie 2")
pacf(dserie2, main = "pacf diff serie 2")
m1=arima(dserie2, order = c(0, 0, 1))
m2=arima(dserie2, order = c(0, 0, 2))
print(m1)
print(m2)
acf(resid(m1), main ="acf residu")
Box.test(resid(m1), lag=10, type="Ljung-Box")
Box.test(resid(m1), lag=10, type="Box-Pierce")
shapiro.test(resid(m1))

#9




