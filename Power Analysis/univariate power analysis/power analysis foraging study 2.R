.libPaths(c("~/x86_64-pc-linux-gnu-library/4.5", .libPaths()))


 library(dplyr)
library(ggplot2)
library(runjags)
library(coda)
library(MASS)
library(LaplacesDemon)
  
  
  #runjags.options(jagspath = "C:/Users/dg04/Documents/JAGS/x64/bin")
  runjags.options(jagspath = "/home/dg04/local/jags/bin/jags")
  
  summary_iterations <- data.frame()  # always use a proper empty data.frame, not NULL

analysis_rep <- function(Niterations) {
  
  for (numbPart in Niterations) {
    
    print(paste0("Starting simulation " ,numbPart))

    data <- read.csv("forage_data.csv")


  # regression on entropy parameter
  x_in <- cbind(data$BAI.total,data$reflect)
  
  # if around 1/6 adults are depressed 
  x_in <- x_in[28:81,]
  
  ##
  
  Np <- numbPart
  
  entropy_in <- data$entropy
  
  entropy_sim <- rnorm(Np,mean(entropy_in,sd(entropy_in)))
  
  x_mean <- colMeans(x_in)
  x_sigma <- cov(x_in)
  x_sim <- mvrnorm(Np,x_mean,x_sigma)
  x_sim[x_sim[,1]<0,1] <- 0
  x_sim[x_sim[,1]>63,1] <- 63
  x_sim[x_sim[,2]<5,2] <- 5
  x_sim[x_sim[,2]>20,2] <- 20
  
  beta0_in <- -1.42
  beta1_in <-  -0.094
  beta2_in <- 0.24
  tau <- 2.96
  nu <- 3.99
  
  
  y <- beta0_in + beta1_in*x_sim[,1] + beta2_in*x_sim[,2] + rnorm(Np,0,tau^(-1/2))
  x <- x_sim
  ##
  
  Ntotal <- nrow(x)
  Nvar <- ncol(x)
  
  ###
  
  dataList = list(
    y=y,
    x=x,
    Ntotal=Ntotal,
    Nvar=Nvar
  )
  
  # model
  
  modelString = "
  
  data {
      ym  <- mean(y)
      ysd <- sd(y)
      for ( i in 1:Ntotal ) {
        zy[i] <- ( y[i] - ym ) / ysd
      }
      
      for ( j in 1:Nvar ) {
        xm[j]  <- mean(x[,j])
        xsd[j] <- sd(x[,j])
        for ( i in 1:Ntotal ) {
          zx[i,j] <- ( x[i,j] - xm[j] ) / xsd[j]
        }
      }
    }
  
  model {

  for ( i in 1:Ntotal ) {
  
        zy[i] ~ dt( mu[i], tau, nu )
          
        mu[i] <- zbeta0 + sum(zbeta[1:Nvar]*zx[i,1:Nvar])
        
    }

    # model parameters

    # priors on coefficients
    
      zbeta0 ~ dnorm(0 , .25 )
      
      for ( k in 1:Nvar ) {
      
      phi[k] ~ dnorm(0,.25)
      zbeta[k] <- delta[k]*phi[k]
      #delta[k] ~ dbern(.5)
      delta[k] <- 1
    
      } 
    
    tau ~ dgamma(.001,.001)
    nu ~ dunif(0,30)
    
    beta[1:Nvar] <- ( zbeta[1:Nvar] / xsd[1:Nvar] ) *ysd
    beta0 <- zbeta0*ysd + ym - sum( zbeta[1:Nvar] * xm[1:Nvar] / xsd[1:Nvar] ) * ysd
    
  }
" # close quote for modelstring
  writeLines(modelString,con="model.txt" )
  
  # initial values for chains
  
  initsList <- function() {
    zbeta0_inits <- rnorm(1,0,4)
    phi_inits <- rnorm(Nvar,0,4)
    return( list( zbeta0 = zbeta0_inits , phi=phi_inits ))
  }
  
  
  parameters = c( "zbeta0", "zbeta","beta0" , "beta" , "tau" , "nu", "delta"
  )
  
  
  output <- run.jags( method="parallel" ,
                      model="model.txt" , 
                      monitor=parameters , 
                      data=dataList ,  
                      inits=initsList , 
                      n.chains=4 ,
                      adapt=1000 ,
                      burnin=1000 , 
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

  write.csv(summary_iterations,"summary_univariate.csv")