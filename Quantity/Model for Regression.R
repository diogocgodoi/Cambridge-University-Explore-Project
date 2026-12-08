  library(runjags)
  library(coda)
  
  data <- read.csv("forage_data.csv")
  
  y <- data$rate
  #x <- as.matrix(data[c(2,3,4,8:11)])
  x <- as.matrix(data[c(2,3,4,8:10,20,21)])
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
      delta[k] ~ dbern(.5)
      #delta[k] <- 1
    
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
                      burnin=20000 , 
                      sample=20000 ,
                      thin=1 ,
                      summarise=FALSE ,
                      plots=FALSE )
  codaSamples = as.mcmc.list( output )
  
  mcmcMat = as.matrix(codaSamples)
  
  paramNames = varnames(codaSamples)
  
  # checks
  
  #autocorr.plot(codaSamples)
  
  ESS = effectiveSize(codaSamples)
  
  plot(codaSamples[,"delta[2]"]) # trace and density plots
  
  #rhat <- gelman.diag(codaSamples, multivariate=TRUE) # gelman-rubin statistic (shrink factor)
  
  #gelman.plot(codaSamples) # plot of shrink factor
  
  # create summary
  
  summary = c("effect","mean","sd","HDI_low","HDI_high")
  
  for ( p in 1:length(paramNames) ) {
    param = mcmcMat[,paramNames[p]]
    stats = c(mean(param),sd(param),HPDinterval(as.mcmc(param), prob=0.95)[1:2])
    row = c(paramNames[p], stats)
    summary = rbind(summary,row)
  }
  
  write.csv(summary,"summary.csv")
  
  nit = nrow(mcmcMat) # number of iterations in sample
  
  beta = array(mcmcMat[,paramNames[substr(paramNames,1,5)=="beta["]],c(nit,Nvar))
  delta = array(mcmcMat[,paramNames[substr(paramNames,1,6)=="delta["]],c(nit,Nvar))
  
  # work out model probabilities
  nmodels <- 2^Nvar
  modelprob <- rep(0,nmodels)
  priorprob <- rep(0,nmodels)
  mlist <- rep(list(0:1), Nvar)
  ms <- expand.grid(mlist)
  
  if ( Nvar == 8 ) {
    
    for ( m in 1:nmodels ) {
      modelprob[m] <- sum(delta[,1]==ms[m,1] & delta[,2]==ms[m,2] & delta[,3]==ms[m,3] & delta[,4]==ms[m,4] & delta[,5]==ms[m,5]
                          & delta[,6]==ms[m,6] & delta[,7]==ms[m,7] & delta[,8]==ms[m,8])/nit
      #priorprob[m] <- prod(dprob*ms[m,] + (1-dprob)*(1-ms[m,]))
    }
    
  } else if ( Nvar == 7 ) {
    
    for ( m in 1:nmodels ) {
      modelprob[m] <- sum(delta[,1]==ms[m,1] & delta[,2]==ms[m,2] & delta[,3]==ms[m,3] & delta[,4]==ms[m,4] & delta[,5]==ms[m,5]
                          & delta[,6]==ms[m,6] & delta[,7]==ms[m,7])/nit
      #priorprob[m] <- prod(dprob*ms[m,] + (1-dprob)*(1-ms[m,]))
    }
    
  }
  
  
  midx <- which(modelprob==max(modelprob))
  ms[midx,]
  
  
  mvar <- modelprob[-1]
  mvidx <- which(mvar==max(mvar))
  ms[mvidx+1,]
  
  
  # calculate bayes factor
  
  bf <- modelprob[midx]/modelprob[mvidx+1]
  
  
  summary(lm(data$entropy~data$BAI.total+data$reflect))
  
  cd <-  cooks.distance(lm(data$entropy~data$BAI.total+data$reflect))
  cleandat <- data[cd<4/81,]
  summary(lm(cleandat$entropy~cleandat$BAI.total+cleandat$reflect))
  