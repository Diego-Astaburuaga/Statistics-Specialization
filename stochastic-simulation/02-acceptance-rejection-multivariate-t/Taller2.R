  # Generating random numbers
  n <- 10000
  
  semilla <- .Random.seed
  sim <- runif(n)
  
  # Generating the binomial
  
  semilla_bin <- .Random.seed
  sim_bin <- runif(n)
  sim_bin <- ifelse(sim_bin <= 1/2, -1, 1)
  hist(sim_bin)
  
  # Generating the laplace
  mu_laplace <- 0
  lambda <- 1
  
  sim <- -log(sim)/2*lambda # exp(lambda)
  
  sim <- ifelse(sim_bin >= 0, -1*sim, sim)
  sim <- mu_laplace + sim
  
  hist(sim, breaks = 100)
  
  # 2 acept rechazo
  #functions:
  
  #f
  
  normal_density <- function(x, mu= 0, sigma2= 1) {
    x <- exp(-(x-mu)^2/2)
    x <- 1/(sqrt(2*pi*sigma2))*x
    return(x)
  }
  
  #g
  
  laplace_density <- function(x, mu= 0, lambda= 1) {
    x <- lambda/2*exp(-lambda*abs(x))
    return(x)
  }
  
  #rlaplace
  
  rlaplace <- function(n, mu=0, lambda=1) {
    sim_bin <- runif(n)
    sim_bin <- ifelse(sim_bin <= 1/2, -1, 1)
    sim <- runif(n)
    sim <- -log(sim)/lambda # exp(lambda)
    sim <- ifelse(sim_bin >= 0, -1*sim, sim)
    sim <- mu + sim
    return(sim)
  }
  
  # respuesta 2
  n <- 10000
  
  sim_laplace <- rlaplace(n, 0, 1)
  sim_unif <- runif(n)
  hist(sim_laplace, breaks = 100)
  
  M <- 1.32
  sim_normal <- sim_laplace[sim_unif <= normal_density(sim_laplace)/(M*laplace_density(sim_laplace, 0 ,1))]
  
  hist(sim_normal, breaks = 150)
  
  mean(sim_normal)
  var(sim_normal)
  
  hist(sim_normal, prob=T, col="skyblue2", breaks = 100)
  curve((1/sqrt(2*pi))*exp(-x^2/2), -4,4, add=T, col="red")
  curve(M*(1/2)*exp(-abs(x)), -4,4, add=T, col="black")
  
  # rnormal.
  
  rnormal <- function(n, mu=0, sigma2=1){
    sim_laplace <- rlaplace(n)
    sim_unif <- runif(n)
    M <- 1.32
    sim_normal <- sim_laplace[sim_unif <= normal_density(sim_laplace)/(M*laplace_density(sim_laplace, 0 ,1))]
    return(sim_normal)
  }
  
  n <- 1000
  nu <- 5
  
  sim_normal <- rnormal(4*n+n*nu)
  
  hist(sim_normal, prob=T, col="skyblue2", breaks = 200)
  curve((1/sqrt(2*pi))*exp(-x^2/2), -4,4, add=T, col="red")
  curve(M*(1/2)*exp(-abs(x)), -4,4, add=T, col="black")
  
  ks.test(sim_normal, "pnorm")
  
# Pregunta 3

n <- 1000
nu <- 5

sim_normal <- rnormal(4*n+n*nu)

#Pregunta 4


  
