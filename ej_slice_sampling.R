rm(list = ls())

#############
# cuando a y b son mayores que 1
a <- 2
b <- 4

# condiciones iniciales
n_iter <- 1000
x_0 <- 0.5
x_muestreadas <- numeric(n_iter)
x_muestreadas[1] <- x_0

# slice sampler
for (t in 2:n_iter){
  # muestrear y uniformemente entre 0 y f(x_{t-1})
  cota_f <- dbeta(x_muestreadas[t-1], a, b)
  y <- runif(1, 0, cota_f)
  
  # encontrar el intervalo A = {x: f(x) >= y}
  f_root <- function(x) {
    dbeta(x, a, b) - y
  }

  L <- uniroot(f_root, c(1e-8, x_muestreadas[t-1]))$root
  R <- uniroot(f_root, c(x_muestreadas[t-1], 1-1e-8))$root
  x_muestreadas[t] <- runif(1, L, R)
}

par(mfrow = c(1, 1))

hist(x_muestreadas, breaks = 30, freq = FALSE, main = "Slice Sampling - Beta(4,2)")
curve(dbeta(x, a, b), add = TRUE, col = "red", lwd = 2)
legend("topright", legend = c("Muestras", "Beta(4,2) teórica"), 
       fill = c("gray", "red"))

cat("Media muestral:", mean(x_muestreadas), "\n")
cat("Media teórica:", a/(a+b), "\n")
cat("Varianza muestral:", var(x_muestreadas), "\n")
cat("Varianza teórica:", (a*b)/((a+b)^2*(a+b+1)), "\n")



#############
rm(list = ls())

# cuando a y b son menores que 1
a <- 0.8
b <- 0.5

# condiciones iniciales
n_iter <- 1000
x_0 <- 0.5
x_muestreadas <- numeric(n_iter)
x_muestreadas[1] <- x_0

counter <- 0

# slice sampler
for (t in 2:n_iter){
  # muestrear y uniformemente entre 0 y f(x_{t-1})
  cota_f <- dbeta(x_muestreadas[t-1], a, b)
  if (cota_f == Inf){
    counter <- counter + 1
    print(x_muestreadas[t-1])
  }
  y <- runif(1, 0, cota_f)
  
  # encontrar el intervalo A = {x: f(x) >= y}
  f_root <- function(x) {
    dbeta(x, a, b) - y
  }
  
  raices <- sort(rootSolve::uniroot.all(f_root, lower = 1e-10, upper = 1-1e-10))
  
  if (length(raices) == 0) {
    # si no hay raíces, muestrear de todo [0,1]
    x_muestreadas[t] <- runif(1, 0, 1)

  } else if (length(raices) == 2) {
    # con a,b < 1, el conjunto es [0,raices[1]] U [raices[2],1]
    length1 <- raices[1]         # longitud de [0,raices[1]]
    length2 <- 1 - raices[2]           # longitud de [raices[2],1]
    p1 <- length1 / (length1 + length2)
    
    if (runif(1) < p1) {
      x_muestreadas[t] <- runif(1, 0, raices[1])
    } else {
      x_muestreadas[t] <- runif(1, raices[2], 1)
    }
  }
}

counter

hist(x_muestreadas, breaks = 30, freq = FALSE, main = "Slice Sampling - Beta(0.7,0.5)")
curve(dbeta(x, a, b), add = TRUE, col = "red", lwd = 2)
legend("topright", legend = c("Muestras", "Beta(0.7,0.5) teórica"), 
       fill = c("gray", "red"))

cat("Media muestral:", mean(x_muestreadas), "\n")
cat("Media teórica:", a/(a+b), "\n")
cat("Varianza muestral:", var(x_muestreadas), "\n")
cat("Varianza teórica:", (a*b)/((a+b)^2*(a+b+1)), "\n")
