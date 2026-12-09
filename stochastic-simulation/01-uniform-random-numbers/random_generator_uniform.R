semilla <- .Random.seed
sim<-runif(10000)

hist(sim)

plot(ecdf(sim))
lines(seq(0,1, l=1000), seq(0,1, l=1000), col ="blue")

mean(sim)*2
var(sim)*12

ks.test(sim, "punif", 0, 1)

# Generating the exp
semilla <- .Random.seed
sim<-runif(10000)

lambda <- 5
sim_exp <- -log(sim)/lambda

hist(sim_exp)

plot(ecdf(sim_exp))

1/mean(sim_exp)
1/sqrt(var(sim_exp))

# Generating the gamma
semilla <- .Random.seed
sim <- runif(10000)

lambda <- 5
gamma <- 4
sim_gamma <- (-log(sim))^(1/gamma)/lambda

hist(sim_gamma)

plot(ecdf(sim_gamma))

# Generating the Weibull
semilla <- .Random.seed
sim <- runif(10000)

lambda <- 1
k <- 0.5
sim_weibull <- (-log(sim))^(1/k)*lambda

hist(sim_weibull)

plot(ecdf(sim_weibull))

# Generating the Bin
semilla <- .Random.seed
sim <- runif(10000)

p <- 0.3

sim_Bin <- numeric()

#ifelse( sim_Bin <= p, 0, 1)

for(num in sim) {
  if(num < p) {
    new = 1
  } else {
    new = 0
  }
  sim_Bin <- c(sim_Bin, new)
}

hist(sim_Bin)
sum(sim_Bin != 0)/10000

# Generating the Unif[0, n]
semilla <- .Random.seed
sim <- runif(10000)

n <- 69

sim_n <- sim*69

hist(sim_n)

plot(ecdf(sim_n))

mean(sim_n)
var(sim_n)