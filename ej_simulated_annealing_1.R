rm(list=ls())
set.seed(123)

objective_function <- function(x) {
  x^2 + 3*sin(2*x) + 2*cos(3*x) + log(1 + x^2)
}

# parámetros
n_iter <- 1000             # número de iteraciones
 T0 <- 5                    # temperatura inicial
cooling_rate <- 0.99       # tasa de enfriamiento
sigma_instr <- 0.8         # desviación de la propuesta
x_current <- 5             # punto inicial
f_current <- objective_function(x_current)

x_samples <- numeric(n_iter)
f_values  <- numeric(n_iter)
x_samples[1] <- x_current
f_values[1]  <- f_current
T <- T0

# simulated annealing
for (t in 2:n_iter) {
  
  # propuesta
  x_proposed <- rnorm(1, mean = x_current, sd = sigma_instr)
  f_proposed <- objective_function(x_proposed)
  
  # cambio en la energía
  delta <- f_proposed - f_current
  
  # aceptacion o rechazo
  if (delta < 0 || runif(1) < exp(-delta / T)) {
    x_current <- x_proposed
    f_current <- f_proposed
  }
  
  x_samples[t] <- x_current
  f_values[t]  <- f_current
  
  # cooling
  T <- T * cooling_rate
}

best_index <- which.min(f_values)
best_x <- x_samples[best_index]
best_f <- f_values[best_index]

cat("Mejor solución encontrada:\n")
cat("x* =", round(best_x, 4), "\n")
cat("f(x*) =", round(best_f, 4), "\n")

par(mfrow = c(2,2))

plot(x_samples, type="l", col="blue", lwd=1.5,
     main="Trayectoria del parámetro", xlab="Iteración", ylab=expression(x))
abline(h = best_x, col="red", lwd=2, lty=2)

plot(f_values, type="l", col="darkgreen", lwd=1.5,
     main="Evolución del valor objetivo", xlab="Iteración", ylab=expression(f(x)))
abline(h = best_f, col="red", lwd=2, lty=2)

curve(objective_function, from=-10, to=10, n=400,
      main="Función objetivo", xlab=expression(x), ylab=expression(f(x)))
points(best_x, best_f, col="red", pch=19, cex=1.2)
legend("topright", legend=c("f(x)", "Mínimo encontrado"), col=c("black","red"),
       lwd=c(1,NA), pch=c(NA,19), bty="n")

hist(x_samples, breaks=30, col="lightgray", freq=FALSE,
     main="Histograma de valores visitados", xlab=expression(x))
abline(v=best_x, col="red", lwd=2, lty=2)

