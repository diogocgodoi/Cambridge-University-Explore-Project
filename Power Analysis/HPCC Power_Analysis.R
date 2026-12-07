.libPaths(c("~/x86_64-pc-linux-gnu-library/4.5", .libPaths()))

library(dplyr)
library(ggplot2)
library(runjags)
library(coda)
library(MASS)
library(LaplacesDemon)

runjags.options(jagspath = "/home/dg04/local/jags/bin/jags")
#runjags.options(jagspath = "C:/Users/dg04/Documents/JAGS/x64/bin")

setwd("/home/dg04/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Results")


summary_iterations <- data.frame()  # always use a proper empty data.frame, not NULL

analysis_rep <- function(Niterations) {
  
  for (numbPart in Niterations) {
    
    print(paste0("Starting simulation " ,numbPart))

idx <- (read.csv("cluster_idx.csv")$x)[28:81]
data <- (read.csv("forage_data.csv"))
data <- data[28:81,]

x_in <- cbind(data$age, data$BDI.total, data$BAI.total, data$brood, data$reflect)

colnames(x_in) <- c(
  "Age",
  "BDI.total",
  "BAI.total",
  "brood",
  "reflect"
)

x_idx <- idx
x_in <- x_in

Np_in <- numbPart
Nc <- 4
pc <- table(idx)/length(idx)
cn <- round(Np_in*pc)
Np <- sum(cn)

sim_pred <- function(predictor) {
  temp_in  <- data[[predictor]]
  temp_sim <- rnorm(Np, mean(temp_in), sd(temp_in))
  return(temp_sim)
}


### Changed from original analysis

x_sim <- NULL
for ( c in 1:Nc ) { # Simulate variables through a multivariate normal dist, for each group
  c_mean <- colMeans(x_in[x_idx==c, ]) # Mean for each group
  c_sigma <- cov(x_in[x_idx==c, ]) # Sigma for each group
  c_sim <- mvrnorm(cn[c],c_mean,c_sigma)
  
  x_sim <- rbind(x_sim,c_sim) # All the predictions for all participants
}

colnames(x_sim) <- paste0(colnames(x_in), "_sim")

###
### Bootstrap these values
###

x_sim[x_sim[,1]<18,1] <- 18 # Age
x_sim[x_sim[,2]<0,2] <- 0 # BDI
x_sim[x_sim[,2]>63,2] <- 63
x_sim[x_sim[,3]<0,3] <- 0 # BAI
x_sim[x_sim[,3]>63,3] <- 63
x_sim[x_sim[,4]<5,4] <- 5 # Reflect
x_sim[x_sim[,4]>20,4] <- 20
x_sim[x_sim[,5]<5,5] <- 5 # Brooding
x_sim[x_sim[,5]>20,5] <- 20


x_sim_list <- as.list(as.data.frame(x_sim))
list2env(x_sim_list, .GlobalEnv)

## Simulate Predictor Values



sim_list <- lapply(names(data)[14:20], sim_pred)
pred_sim_names <- paste0(names(data)[14:20], "_sim")
names(sim_list) <- pred_sim_names
list2env(sim_list, .GlobalEnv)



## The beta variables for each group: Fetch from Anna.

beta0_in <- c(0,3.364,-1.667,2.566)
beta1_in <- c(0,-0.049,0.0216,-0.0467)
beta2_in <- c(0,-0.184,0.1065,-0.054)
beta3_in <- c(0,0.074,-0.10787,0.00309)
beta4_in <- c(0,-0.318,-0.1536,-0.02505)
beta5_in <- c(0,0.2826,-0.07775,-0.01398)

explambda <- matrix(0,Np,Nc)
for ( c in 1:Nc ) {
  explambda[,c] <- exp(beta0_in[c] + beta1_in[c]*Age_sim + beta2_in[c]*BDI.total_sim + beta3_in[c]*BAI.total_sim + beta4_in[c]*brood_sim + beta5_in[c]*reflect_sim) # Linear regression to determine the K-Means Cluster the person belongs to. 
}

mu <- explambda / rowSums(explambda) # Normalised

# Variables

Nc <- 4
y <-  rcat( Np,mu ) # Group membership based on regression analysis
x <- x_sim 
zx <- scale(x) # Normalised Scores
Ntotal <- length(y)
Nvar <- ncol(x_in)


dataList = list(
  y=y,
  x=x,
  Ntotal=Ntotal,
  Nvar=Nvar,
  Nc=Nc
)

modelString = "
  

  
  data {
    for ( j in 1:Nvar ) {
      xm[j]  <- mean(x[,j])
      xsd[j] <-   sd(x[,j])
      for ( i in 1:Ntotal ) {
        zx[i,j] <- ( x[i,j] - xm[j] ) / xsd[j]
      }

    }
  }
  
  model {

  for ( i in 1:Ntotal ) {
  
        y[i] ~ dcat( mu[1:Nc,i] )
          
        mu[1:Nc,i] <- explambda[1:Nc,i] / sum(explambda[1:Nc,i])
        
        for ( k in 1:Nc ) {
          explambda[k,i] <- exp(zbeta0[k] + sum(zbeta[k,1:Nvar]*zx[i,1:Nvar]) )
        }
    }

    # model parameters
    
    zbeta0[1] <- 0
    for ( j in 1:Nvar ) {
      zbeta[1,j] <- 0 }
    
    for ( k in 2:Nc ) {
      zbeta0[k] ~ dnorm(0, 20^(-1/2))
      for ( j in 1:Nvar ) {
        zbeta[k,j] ~ dnorm(0, 20^(-1/2))
      }
    }
    
    for ( k in 1:Nc ) {
      beta[k,1:Nvar] <- zbeta[k,1:Nvar] / xsd[1:Nvar] 
      beta0[k] <- zbeta0[k] - sum( zbeta[k,1:Nvar] * xm[1:Nvar] / xsd[1:Nvar] )
    }
   
  }
"

writeLines(modelString,con="model.txt")

initsList <- function() {
  beta0_inits <- rnorm(5,0,10)
  beta1_inits <- rnorm(5,0,10)
  beta2_inits <- rnorm(5,0,10)
  beta3_inits <- rnorm(5,0,10)
  beta4_inits <- rnorm(5,0,10)
  beta5_inits <- rnorm(5,0,10)
  return( list( beta0 = beta0_inits , beta1=beta1_inits , beta2=beta2_inits, beta3=beta3_inits, beta4 = beta4_inits, beta5 = beta5_inits))
}

parameters = c( "zbeta0" , "zbeta" , "beta0" , "beta"
)


output <- run.jags( method="parallel" ,
                    model="model.txt" , 
                    monitor=parameters , 
                    data=dataList ,  
                    #inits=initsList , 
                    n.chains=4 ,
                    adapt=1000 ,
                    burnin=1000, 
                    sample=1000 ,
                    thin=1 ,
                    summarise=FALSE ,
                    plots=FALSE )

codaSamples = as.mcmc.list( output )

mcmcMat = as.matrix(codaSamples)

paramNames = varnames(codaSamples)

# checks

#autocorr.plot(codaSamples)

ESS = effectiveSize(codaSamples)

#plot(codaSamples[,"delta[1]"]) # trace and density plots

#rhat <- gelman.diag(codaSamples, multivariate=TRUE) # gelman-rubin statistic (shrink factor)

#gelman.plot(codaSamples) # plot of shrink factor

# create summary

# Create summary_df from codaSamples
summary_list <- lapply(paramNames, function(p) {
  param <- mcmcMat[, p]
  hpd <- HPDinterval(as.mcmc(param), prob=0.95)
  data.frame(
    effect = p,
    mean = mean(param),
    sd = sd(param),
    HDI_low = hpd[1],
    HDI_high = hpd[2],
    NumberPart = numbPart,
    stringsAsFactors = FALSE
  )
})
summary_df <- do.call(rbind, summary_list)
summary_iterations <- rbind(summary_iterations, summary_df)



  }
  return(summary_iterations)  # ✅ must return at the end
    }

iterations <- seq(10, 1000, 10)
summary_iterations <- analysis_rep(iterations)

write.csv(summary_iterations, "summary_iterations_proportions")




  
                
      


