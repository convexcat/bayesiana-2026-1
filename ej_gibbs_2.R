rm(list=ls())
set.seed(123)

# Simulando los datos
n <- 100
x <- runif(n, 0, 10)
beta0_true <- 2
beta1_true <- 0.5
sigma_true <- 1
y <- beta0_true + beta1_true * x + rnorm(n, 0, sigma_true)

X <- cbind(1, x)

tau2 <- 10^2
a0 <- 2
b0 <- 1

n_iter <- 5000
beta_samples <- matrix(0, n_iter, 2)
sigma2_samples <- numeric(n_iter)

beta <- c(0, 0)
sigma2 <- 1


for (t in 1:n_iter) {
  Sigma_beta <- solve(t(X) %*% X / sigma2 + diag(1/tau2, 2))
  mu_beta <- Sigma_beta %*% (t(X) %*% y / sigma2)
  beta <- MASS::mvrnorm(1, mu_beta, Sigma_beta)
  
  a_n <- a0 + n / 2
  b_n <- b0 + 0.5 * sum((y - X %*% beta)^2)
  sigma2 <- 1 / rgamma(1, shape = a_n, rate = b_n)
  
  beta_samples[t, ] <- beta
  sigma2_samples[t] <- sigma2
}

# y = b0 + b1*x1 + error 
apply(beta_samples, 2, mean)
mean(sigma2_samples)

par(mfrow = c(1,3))
plot(beta_samples[,1], type = "l", main = expression(beta[0]))
plot(beta_samples[,2], type = "l", main = expression(beta[1]))
plot(sigma2_samples, type = "l", main = expression(sigma^2))


