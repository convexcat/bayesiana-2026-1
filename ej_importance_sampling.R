rm(list = ls())

set.seed(33)
n <- 2000
df <- 6    
desviacion=5
media=2

x_norm <- rnorm(n, mean = media, sd = desviacion)
pesos <- dt(x_norm, df = df) / dnorm(x_norm, mean = media, sd = desviacion)

second_moment <- mean(x_norm^2 * pesos);second_moment

theoretical <- df / (df - 2);theoretical

library(ggplot2)

x <- seq(-10, 10, length.out = 1000)

normal_density <- dnorm(x, mean = media, sd = desviacion)
t_times_x2 <- dt(x, df = df) * x^2

plot_data <- data.frame(
  x = x,
  normal = normal_density,
  t_times_x2 = t_times_x2
)

ggplot(plot_data) +
  geom_line(aes(x = x, y = normal, color = "normal"), linewidth = 1) +
  geom_line(aes(x = x, y = t_times_x2, color = "t * x^2"), linewidth = 1) +
  labs(title = "Comparacion de densidades",
       x = "x",
       y = "",
       color = "Funciones") +
  scale_color_manual(values = c("normal" = "red", 
                                 
                                "t * x^2" = "green")) +
  theme_minimal()

cumulative_estimates <- cumsum(x_norm^2 * pesos) / 1:n

convergence_data <- data.frame(
  n = 1:n,
  estimate = cumulative_estimates,
  theoretical = rep(theoretical, n)
)

ggplot(convergence_data, aes(x = n)) +
  geom_line(aes(y = estimate, color = "Estimación"), linewidth = 0.8) +
  geom_line(aes(y = theoretical, color = "Real"), linewidth = 1, linetype = "dashed") +
  labs(title = "Convergencia",
       x = "tamaño de muestra",
       y = "estimado",
       color = "") +
  theme_minimal() +
  xlim(0,2000)
  ylim(1.5, 2.5)
  
  