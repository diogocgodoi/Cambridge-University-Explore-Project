library(dplyr)
library(runjags)
library(coda)
library(purrr)
library(tidyverse)

#runjags.options(jagspath = "C:/Users/dg04/Documents/JAGS/x64/bin")
runjags.options(jagspath = "/home/dg04/local/jags/bin/jags")

#datapath <- "U:/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/jags_data" # Set to Where the data is.
datapath <- "/home/dg04/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/jags_data"
setwd(datapath) 

Np <- as.integer(read.csv("Np.csv")) # Number of participants
Nvar <- as.integer(read.csv("Nvar.csv")) # Number of predictors

dataList = list(
  y        = as.vector(read.csv("y.csv")[,1]),          # Whether a given reward was visited or not
  ID       = as.vector(read.csv("ID.csv")[,1]),         # Vector with total observations per ID
  zx       = as.matrix(read.csv("zx.csv")),             # Variables of Scaled Predictors
  Ntotal   = as.integer(read.csv("Ntotal.csv")[1,1]),   # Total observations
  Np       = as.integer(read.csv("Np.csv")[1,1]),       # Number of participants
  Nvar     = as.integer(read.csv("Nvar.csv")[1,1]),     # Number of predictors
  capacity = as.vector(read.csv("capacity.csv")[,1])    # Whether the person has enough capacity to reach the first landmark
)

print("Data Loaded!")

# model

modelString = "

  model {

  for ( i in 1:Ntotal ) {

        y[i] ~ dbern( theta[i] )

        theta[i] <- ilogit( beta0[ID[i]] + sum(beta[ID[i],1:Nvar]*zx[i,1:Nvar])) * capacity[i]

    }

    # model parameters

    # priors on coefficients
    for ( j in 1:Np ) {

      beta0[j] ~ dnorm(mu0 , tau0 )

      for ( k in 1:Nvar ) {

      beta[j,k] ~ dnorm(mu[k], tau[k] )

      }
    }


    mu0 ~ dnorm(0,.01)
    tau0 ~ dgamma(.001,.001)

    for ( k in 1:Nvar ) {
    mu[k] ~ dnorm(0,.01)
    tau[k] ~ dgamma(.001,.001)
    }


  }
"
setwd(datapath) # Set to Where the data is.


# close quote for modelstring
writeLines(modelString,con="model.txt" )

# initial values for chains

initsList <- function() {
  beta0_inits <- rnorm(Np, 0, 1)                  # participant intercepts
  beta_inits  <- matrix(rnorm(Np * Nvar, 0, 1), nrow = Np, ncol = Nvar)
  mu0_inits   <- rnorm(1, 0, 1)
  tau0_inits  <- rgamma(1, 1, 1)                  # must be positive
  mu_inits    <- rnorm(Nvar, 0, 1)
  tau_inits   <- rgamma(Nvar, 1, 1)

  list(
    beta0 = beta0_inits,
    beta  = beta_inits,
    mu0   = mu0_inits,
    tau0  = tau0_inits,
    mu    = mu_inits,
    tau   = tau_inits,
    .RNG.name = "base::Mersenne-Twister",
    .RNG.seed = sample.int(1e6,1)
  )
}

parameters = c( "beta0" , "beta" ,"mu0" , "tau0" , "mu" , "tau"
)

# --------------
# Bayesian Model
# --------------

options(mc.cores = as.integer(Sys.getenv("SLURM_CPUS_PER_TASK")))

print("Starting JAGS!")

output <- run.jags( method="parallel" ,
                    model="model.txt" ,
                    monitor=parameters ,
                    data=dataList ,
                    inits=initsList ,
                    n.chains=4 ,
                    adapt  = 2000,
                    burnin = 2000,
                    sample = 10000,
                    thin=1 ,
                    summarise=FALSE ,
                    plots=FALSE )

codaSamples <- as.mcmc.list(output)  # add this back
mcmcMat <- as.matrix(codaSamples)
write.csv(mcmcMat, "/home/dg04/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/Output/jags_samples.csv")
print("JAGS Analysis Done!!")
