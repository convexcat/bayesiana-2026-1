rm(list=ls())
set.seed(123)

# simulando los datos para la regresión logística
n <- 5000
x1 <- rnorm(n, 0, 2)
x2 <- rnorm(n, 1, 1.5)
beta0_true <- -0.5
beta1_true <- 1.2
beta2_true <- -0.8

# probabilidades
linear_pred <- beta0_true + beta1_true * x1 + beta2_true * x2
prob <- 1 / (1 + exp(-linear_pred)) # funcion sigmoide

# generar variable respuesta binaria
y <- rbinom(n, 1, prob)

# matriz de diseño
X <- cbind(1, x1, x2)
p <- ncol(X)

# parametros del prior para beta ~ N(0, sigma2_beta * I)
sigma2_beta <- 10^2

# parametros
n_iter <- 20000
beta_samples <- matrix(0, n_iter, p)
colnames(beta_samples) <- c("beta0", "beta1", "beta2")

# condiciones iniciales
beta_current <- rep(0, p)
beta_samples[1, ] <- beta_current
prop_sigma <- diag(0.01, p)  # matriz de covarianza para la propuesta
#prop_sigma <- matriz
prop_sigma

# log-posterior
log_posterior <- function(beta, X, y, sigma2_beta) {
  linear_pred <- X %*% beta
  prob <- 1 / (1 + exp(-linear_pred))
  
  # log-verosimilitud (evitar problemas numéricos con probabilidades en los límites)
  prob <- pmin(pmax(prob, 1e-10), 1 - 1e-10)  # truncar para estabilidad numérica
  log_lik <- sum(y * log(prob) + (1 - y) * log(1 - prob))
  
  # log-prior (normal)
  log_prior <- sum(dnorm(beta, 0, sqrt(sigma2_beta), log = TRUE))
  
  return(log_lik + log_prior)
}

for (t in 2:n_iter) {
  # propuesta
  beta_proposed <- MASS::mvrnorm(1, beta_current, prop_sigma)
  
  # log-ratio de aceptación
  log_ratio <- log_posterior(beta_proposed, X, y, sigma2_beta) - 
    log_posterior(beta_current, X, y, sigma2_beta)
  
  # ratio de aceptación (exponencial del log-ratio)
  alpha <- min(1, exp(log_ratio))
  
  # aceptar o rechazar
  if (runif(1) < alpha) {
    beta_current <- beta_proposed
  }
  
  beta_samples[t, ] <- beta_current
}

# resultados
cat("Parámetros verdaderos:\n")
cat("beta0 =", beta0_true, "beta1 =", beta1_true, "beta2 =", beta2_true, "\n\n")

cat("Estimaciones MCMC (post-burnin):\n")
burnin <- 2000
post_burnin <- beta_samples[-(1:burnin), ]
apply(post_burnin, 2, mean)
apply(post_burnin, 2, quantile, c(0.025, 0.975))

# comparar con regresión logistica frecuentista
glm_fit <- glm(y ~ x1 + x2, family = binomial)
summary(glm_fit)

# graficas
par(mfrow = c(2, 3))

plot(beta_samples[, 1], type = "l", main = expression(beta[0]), 
     xlab = "Iteración", ylab = "Valor")
abline(h = beta0_true, col = "red", lwd = 2)

plot(beta_samples[, 2], type = "l", main = expression(beta[1]), 
     xlab = "Iteración", ylab = "Valor")
abline(h = beta1_true, col = "red", lwd = 2)

plot(beta_samples[, 3], type = "l", main = expression(beta[2]), 
     xlab = "Iteración", ylab = "Valor")
abline(h = beta2_true, col = "red", lwd = 2)

plot(density(post_burnin[, 1]), main = expression("Posterior de" ~ beta[0]),
     xlab = expression(beta[0]), col = "blue", lwd = 2)
abline(v = beta0_true, col = "red", lwd = 2)
legend("topright", legend = c("Posterior MCMC", "Valor verdadero"), 
       col = c("blue", "red"), lwd = 2, bty = "n")

plot(density(post_burnin[, 2]), main = expression("Posterior de" ~ beta[1]),
     xlab = expression(beta[1]), col = "blue", lwd = 2)
abline(v = beta1_true, col = "red", lwd = 2)
legend("topright", legend = c("Posterior MCMC", "Valor verdadero"), 
       col = c("blue", "red"), lwd = 2, bty = "n")

plot(density(post_burnin[, 3]), main = expression("Posterior de" ~ beta[2]),
     xlab = expression(beta[2]), col = "blue", lwd = 2)
abline(v = beta2_true, col = "red", lwd = 2)
legend("topright", legend = c("Posterior MCMC", "Valor verdadero"), 
       col = c("blue", "red"), lwd = 2, bty = "n")

acceptances <- sum(diff(beta_samples[, 1]) != 0) / (n_iter - 1)
cat("\nTasa de aceptación:", round(acceptances, 3), "\n")

cat("\nMatriz de correlación posterior:\n")
matriz <- cor(post_burnin); matriz

