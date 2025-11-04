rm(list=ls())
set.seed(123)

objective_function <- function(x, y) {
  x^2/3 + y^2/4 + 3*sin(2*x) + cos(3*y) + log(1 + x^2 + y^2)
}

# parámetros
n_iter <- 2000
T0 <- 5
cooling_rate <- 0.995
sigma_instr <- 0.8

# condición inicial
x_current <- 4
y_current <- -3
f_current <- objective_function(x_current, y_current)

# vectores para guardar la trayectoria
x_samples <- numeric(n_iter)
y_samples <- numeric(n_iter)
f_values  <- numeric(n_iter)

x_samples[1] <- x_current
y_samples[1] <- y_current
f_values[1]  <- f_current
T <- T0

# simulated annealing
for (t in 2:n_iter) {
  
  # propuesta
  x_proposed <- rnorm(1, mean = x_current, sd = sigma_instr)
  y_proposed <- rnorm(1, mean = y_current, sd = sigma_instr)
  f_proposed <- objective_function(x_proposed, y_proposed)
  
  delta <- f_proposed - f_current
  
  # aceptacion o rechazo
  if (delta < 0 || runif(1) < exp(-delta / T)) {
    x_current <- x_proposed
    y_current <- y_proposed
    f_current <- f_proposed
  }
  
  # guardar
  x_samples[t] <- x_current
  y_samples[t] <- y_current
  f_values[t]  <- f_current
  
  # cooling
  T <- T * cooling_rate
}

best_index <- which.min(f_values)
best_x <- x_samples[best_index]
best_y <- y_samples[best_index]
best_f <- f_values[best_index]

cat("Mejor solución encontrada:\n")
cat("x* =", round(best_x, 3), 
    " y* =", round(best_y, 3), 
    " f(x*,y*) =", round(best_f, 3), "\n")

par(mfrow = c(1, 1))

plot(f_values, type="l", col="darkgreen", lwd=1.5,
     main="Evolución del valor objetivo", 
     xlab="Iteración", ylab=expression(f(x,y)))
abline(h = best_f, col="red", lwd=2, lty=2)

plot(x_samples, y_samples, type="l", col="blue",
     main="Trayectoria en el espacio (x,y)", 
     xlab=expression(x), ylab=expression(y))
points(best_x, best_y, col="red", pch=19, cex=1.2)

x_seq <- seq(-6, 6, length=200)
y_seq <- seq(-6, 6, length=200)
z_matrix <- outer(x_seq, y_seq, Vectorize(objective_function))

contour(x_seq, y_seq, z_matrix, nlevels=30, col="black",
        main="Mapa de contornos con trayectoria",
        xlab=expression(x), ylab=expression(y))
#lines(x_samples, y_samples, col="blue", lwd=1.5)
points(best_x, best_y, col="red", pch=19, cex=1.2)

persp_graph <- persp(x_seq, y_seq, z_matrix, theta=35, phi=30,
      col="lightblue", shade=0.5, border=NA,
      main="Paisaje de energía f(x,y)",
      xlab="x", ylab="y", zlab="f(x,y)")
point_proj <- trans3d(best_x, best_y, best_f, persp_graph)
points(point_proj, col="red", pch=19, cex=1.5)

library(rgl)
open3d()
bg3d("white")
material3d(col="lightblue", alpha=0.8)
surface3d(x_seq, y_seq, z_matrix, color="lightblue", alpha=0.8)

axes3d(edges=c("x--", "y--", "z--"))
title3d(xlab="x", ylab="y", zlab="f(x,y)")

points3d(best_x, best_y, best_f, col="red", size=8)
text3d(best_x, best_y, best_f, texts="Min", col="red", adj=1)
lines3d(x_samples, y_samples, f_values, col="blue", lwd=2)

