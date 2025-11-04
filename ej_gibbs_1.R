rm(list=ls())
set.seed(3)

n <- 30
# Observaciones

a_true <- 10
b_true <- 0.96/10
x <- rexp(n, rate = a_true * b_true)
S <- sum(x)

n_iter <- 20000
burn   <- 0
a_samples <- numeric(n_iter)
b_samples <- numeric(n_iter)

a_curr <- 1 # Inicial de a
b_curr <- 1 # Inicial de b

for (iter in 1:n_iter) {
  # a | b, x  ~ Ga(shape = n+1, rate = b*S + 1)
  shape_a <- n + 1
  rate_a  <- b_curr * S + 1
  a_curr <- rgamma(1, shape = shape_a, rate = rate_a)
  
  # b | a, x  ~ Ga(shape = n+1, rate = a*S + 1)
  shape_b <- n + 1
  rate_b  <- a_curr * S + 1
  b_curr <- rgamma(1, shape = shape_b, rate = rate_b)
  
  a_samples[iter] <- a_curr
  b_samples[iter] <- b_curr
}

idx <- seq(burn + 1, n_iter)
a_post <- a_samples[idx]
b_post <- b_samples[idx]


mean(a_post)
var(a_post)
quantile(a_post, c(0.025, 0.975))

mean(b_post)
var(b_post)
quantile(b_post, c(0.025, 0.975))

mean(a_post*b_post)

par(mfrow = c(2,2))
plot(a_post, type = "l", main = expression(trace~a), ylab = "")
hist(a_post, breaks = 30, main = expression(paste("Posterior de ", a)), xlab = "")
plot(b_post, type = "l", main = expression(trace~b), ylab = "")
hist(b_post, breaks = 30, main = expression(paste("Posterior de ", b)), xlab = "")


