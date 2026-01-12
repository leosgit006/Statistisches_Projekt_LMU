## 1a)
perform_test <- function(sample_size, mu_0, sigma, delta, alpha) {
  X <- rnorm(sample_size, mean = mu_0 + delta, sd = sigma)
  res <- t.test(X, mu = mu_0, alternative = "less", conf.level = 1 - alpha)
  return(res$p.value < alpha)
}

##1b)
simulation_based_power <- function(sim_size, sample_size, delta, alpha) {
  rejections <- replicate(sim_size, perform_test(sample_size, 0, 1, delta, alpha))
  return(mean(rejections))
}

## 1c)

alpha_val <- 0.05
mu_0_val <- 0
sigma_val <- 1
n_val <- 50
sim_size_val <- 250

deltas <- seq(-1, 1, by = 0.05)

power_n50 <- sapply(deltas, function(d) {
  simulation_based_power(sim_size_val, n_val, d, alpha_val)
})

power_n10 <- sapply(deltas, function(d) {
  simulation_based_power(sim_size_val, 10, d, alpha_val)
})

plot(deltas, power_n50, type = "l", col = "blue", lwd = 2,
     xlab = expression(delta), ylab = "Simulierte Power",
     main = "Power-Kurve des einseitigen t-Tests")
lines(deltas, power_n10, col = "green", lwd = 2)
abline(h = alpha_val, col = "red", lty = 2)

legend("topright", legend = c("n = 50", "n = 10", "Alpha = 0.05"),
       col = c("blue", "green", "red"), lty = c(1, 1, 2), lwd = 2)

## 11.3a)

boxplot(Sepal.Width ~ Species, data = iris, 
        main = "Kelchblattbreite nach Iris-Spezies",
        xlab = "Spezies", ylab = "Sepal Width (cm)", 
        col = c("lightblue", "lightgreen", "lightpink"))
# Setosa weist die größte Kelchblattbreite auf, wobei der Median deutlich über den anderen beiden Arten liegt.
# versicolor hat geringste Breite.
# virginica liegt zwischen den anderen.

## 11.3b)
##ii)
t.test(iris$Sepal.Width[iris$Species == "setosa"], iris$Sepal.Width[iris$Species == "virginica"])
## H0 wird abgelehnt.

t.test(iris$Sepal.Width[iris$Species == "virginica"], iris$Sepal.Width[iris$Species == "versicolor"])
## Ho wird abgelehnt.

## 11.3c)
## Da bereits alle Einzelvergleiche in (b) signifikant waren, wird die Hypothese, dass alle Arten identisch sind, auf dem Niveau α=0.05 abgelehnt
## Wenn man mehrere t-Tests am selben Datensatz durchführt, steigt die Wahrscheinlichkeit für einen Fehler 1. Art (ein fälschlicherweise signifikantes Ergebnis)
## Um das globale Niveau von 0.05 zu halten, müsste man eine Bonferroni-Korrektur durchführen (jeden Test gegen α/3≈0.0166 prüfen) oder direkt eine ANOVA (Varianzanalyse) rechnen. Da die p-Werte in (b) jedoch alle sehr klein sind (alle unter 0.0166), bleibt die Entscheidung "Ungleich" auch nach der Korrektur bestehen.