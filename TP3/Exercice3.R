#Exercice3:
library(datasets)

data(EuStockMarkets)
cac = EuStockMarkets[, "CAC"]

#1
logcac = c(log(cac))
logcac.hw = HoltWinters(logcac, alpha = 0.6, beta=FALSE, gamma = FALSE)
plot(logcac.hw)

#2
logcac.hw_auto = HoltWinters(logcac, beta =FALSE, gamma= FALSE)
plot(logcac.hw_auto)

#3
coeff_a = logcac.hw_auto$coefficients[1]
cat("Coefficient a de la prédiction :", coeff_a, "\n")

#4
sse1 = logcac.hw$SSE
sse2 = logcac.hw_auto$SSE
cat("Erreur quadratique pour le 1 :", sse_simple, "\n")
cat("Erreur quadratique pour le 2 :", sse_auto, "\n")

#5
beta = 0.4
logcac2.hw =HoltWinters(logcac, alpha=1-beta^2, beta=(1-beta) / (1 + beta), gamma = FALSE)
plot(logcac2.hw)

#6
logcac4.hw = HoltWinters(logcac, gamma = FALSE)
plot(logcac4.hw)

#7
coefficients_hw =logcac4.hw$coefficients
a =coefficients_hw[1]
b = coefficients_hw[2]
cat("Coefficient a :", a, "\n")
cat("Coefficient b :", b, "\n")

#8
prevision_simple=predict(logcac.hw, 10)
cat("Prévision lissage simple", prevision_simple, "\n")

prevision_optimal=predict(logcac4.hw, 10)
cat("Prévision lissage HW optimal ", prevision_optimal, "\n")

#9
plot(logcac, type = "l", xlim = c(0, 2200))
z = ts(c(fitted(logcac4.hw)[, 1], predict(logcac4.hw, 260)), start=3, frequency= 1)
lines(z, col = "red")


#10

#DAX

data(EuStockMarkets)

dax = EuStockMarkets[, "DAX"]

#1
logdax = c(log(dax))
logdax.hw = HoltWinters(logdax, alpha = 0.6, beta = FALSE, gamma = FALSE)
plot(logdax.hw)

#2
logdax.hw_auto = HoltWinters(logdax, beta = FALSE, gamma = FALSE)
plot(logdax.hw_auto)

#3
coeff_a_dax = logdax.hw_auto$coefficients[1]
cat("Coefficient a de la prédiction :", coeff_a_dax, "\n")

#4
sse1_dax = logdax.hw$SSE
sse2_dax = logdax.hw_auto$SSE
cat("Erreur quadratique pour le 1 :", sse1_dax, "\n")
cat("Erreur quadratique pour le 2 :", sse2_dax, "\n")

#5
beta = 0.4
logdax2.hw = HoltWinters(logdax, alpha = 1 - beta^2, beta = (1 - beta) / (1 + beta), gamma = FALSE)
plot(logdax2.hw)

#6
logdax4.hw = HoltWinters(logdax, gamma = FALSE)
plot(logdax4.hw)

#7
coefficients_hw_dax = logdax4.hw$coefficients
a_dax = coefficients_hw_dax[1]
b_dax = coefficients_hw_dax[2]
cat("Coefficient a :", a_dax, "\n")
cat("Coefficient b :", b_dax, "\n")

#8
prevision_simple_dax = predict(logdax.hw, 10)
cat("Prévision lissage simple :", prevision_simple_dax, "\n")

prevision_optimal_dax = predict(logdax4.hw, 10)
cat("Prévision lissage HW optimal:", prevision_optimal_dax, "\n")

#9
plot(logdax, type = "l", xlim = c(0, 2200))
z_dax = ts(c(fitted(logdax4.hw)[, 1], predict(logdax4.hw, 260)), start = 3, frequency = 1)
lines(z_dax, col = "red")

