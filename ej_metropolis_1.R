rm(list=ls())
set.seed(123)

# mezcla de dos normales
target_distribution <- function(theta) {
  0.3 * dnorm(theta, mean = -4, sd = 1) + 0.7 * dnorm(theta, mean = 2, sd = 1.5)
}

# parametros
n_iter <- 500
theta_samples <- numeric(n_iter)
sigma_instr <- 1.2

# condicion inicial
theta_current <- 0
theta_samples[1] <- theta_current

for (t in 2:n_iter) {
  
  theta_proposed <- rnorm(1, mean = theta_current, sd = sigma_instr)
  # como la instrumental es simetrica, Q(a|b)=Q(b|a) por lo 
  # que se simplifica la expresion
  ratio <- target_distribution(theta_proposed) / target_distribution(theta_current)
  alpha <- min(1, ratio)
  
  # aceptar o rechazar con alpha de proba
  if (runif(1) < alpha) {
    theta_current <- theta_proposed
  }
  
  theta_samples[t] <- theta_current
}

# resultados
mean(theta_samples)
quantile(theta_samples, c(0.025, 0.975))

ost_burnin <- theta_samples[-c(1:100)]

par(mfrow = c(2, 2))

plot(theta_samples, type = "l", main = "Trayectoria de la Cadena MCMC", 
     xlab = "Iteración", ylab = expression(theta))
abline(h = c(-4, 2), col = "red", lty = 2, lwd = 2)

hist(theta_samples[-c(1:1000)], breaks = 30, freq = FALSE, 
     main = "Distribución Objetivo vs MCMC",
     xlab = expression(theta), ylab = "Densidad")
curve(target_distribution(x), from = -6, to = 8, add = TRUE, 
      col = "red", lwd = 2)
legend("topright", legend = c("MCMC", "Verdadera"), 
       fill = c("gray", "red"), bty = "n")

acf(theta_samples, main = "Autocorrelación")

plot(ecdf(theta_samples), main = "Función de Distribución Acumulada")
curve(0.3 * pnorm(x, -4, 1) + 0.7 * pnorm(x, 2, 1.5), 
      from = -6, to = 8, add = TRUE, col = "red", lwd = 2)
legend("topleft", legend = c("MCMC", "Verdadera"), 
       col = c("black", "red"), lwd = 2, bty = "n")

post_burnin <- theta_samples[-c(1:100)]
mean(post_burnin)
var(post_burnin)
median(post_burnin)

