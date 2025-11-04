rm(list=ls())
set.seed(123)

# Simulando los datos
n <- 100
x <- runif(n, 0, 10)
beta0_true <- 2
beta1_true <- 0.5
sigma_true <- 1
y <- beta0_true + beta1_true * x + rnorm(n, 0, sigma_true)

model <- lm(y~x)
summary(model)

X <- cbind(1, x)

nu <- 4  # grados de libertad para la t-student
a0 <- 2
b0 <- 1

n_iter <- 6000
beta_samples <- matrix(0, n_iter, 2)
sigma2_samples <- numeric(n_iter)
lambda_samples <- matrix(0, n_iter, 2)

# valores iniciales
beta <- c(0, 0)
sigma2 <- 1
lambda <- c(1, 1)

for (t in 1:n_iter) {
  # 1. muestrear beta de normal multivariante (condicional en lambda)
  Lambda <- diag(1/lambda)  # matriz de precision
  Sigma_beta <- solve(t(X) %*% X / sigma2 + Lambda)
  mu_beta <- Sigma_beta %*% (t(X) %*% y / sigma2)
  beta <- MASS::mvrnorm(1, mu_beta, Sigma_beta)
  
  # 2. muestrear sigma2 de gamma inversa
  a_n <- a0 + n / 2
  b_n <- b0 + 0.5 * sum((y - X %*% beta)^2)
  sigma2 <- 1 / rgamma(1, shape = a_n, rate = b_n)
  
  # 3. muestrear lambda de gamma inversa
  for (j in 1:2) {
    shape_lambda <- (nu + 1) / 2
    rate_lambda <- (nu + beta[j]^2 / sigma2) / 2
    lambda[j] <- 1 / rgamma(1, shape = shape_lambda, rate = rate_lambda)
  }
  
  beta_samples[t, ] <- beta
  sigma2_samples[t] <- sigma2
  lambda_samples[t, ] <- lambda
}

apply(beta_samples, 2, mean)
mean(sigma2_samples)

par(mfrow = c(2, 3))
plot(beta_samples[,1], type = "l", main = expression(beta[0]))
plot(beta_samples[,2], type = "l", main = expression(beta[1]))
plot(sigma2_samples, type = "l", main = expression(sigma^2))
plot(lambda_samples[,1], type = "l", main = expression(lambda[0]))
plot(lambda_samples[,2], type = "l", main = expression(lambda[1]))

par(mfrow = c(1, 3))
plot(density(beta_samples[,1]), main = expression(beta[0]))
abline(v = beta0_true, col = "red", lwd = 2)
plot(density(beta_samples[,2]), main = expression(beta[1]))
abline(v = beta1_true, col = "red", lwd = 2)
plot(density(sigma2_samples), main = expression(sigma^2))
abline(v = sigma_true^2, col = "red", lwd = 2)
