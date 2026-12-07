.libPaths(c("~/R/library", .libPaths()))


library(runjags)
library(coda)
library(MASS)
library(LaplacesDemon)

#runjags.options(jagspath = "/home/dg04/local/jags/bin/jags")
runjags.options(jagspath = "C:/Users/dg04/Documents/JAGS/x64/bin")
setwd("U:/foraging task/Power Analysis/multivatiate power analysis")


  idx <- read.csv("cluster_idx.csv")$x
  data <- read.csv("forage_data.csv")
  
  x_in <- data$BDI.total
  
  ##
  
  Np_in <- 300
  Nc <- 4
  pc <- c(.5,.21,.08,.21)
  cn <- round(Np_in*pc)
  Np <- sum(cn)
  
  ### Need to change this for my analysis 
  
  BDI_sim <- NULL
  for ( c in 1:Nc ) { # Simulate BDI through a normal dist, for each group
    BDI_csim <- rnorm(cn[c],mean(x_in[idx==c]),sd(x_in[idx==c])) # Estimate n normal observations with mean and standard deviation from each distinct group.
    BDI_sim <- c(BDI_sim,BDI_csim) # All the BDI predictions for all participants
  }
  
  # The beta variables for each group: Fetch from Anna.
  
  beta0_in <- c(0,0.38,-2.07,-0.28)
  beta1_in <- c(0,-0.1,0.1,-0.1)
  
  explambda <- matrix(0,Np,Nc)
  for ( c in 1:Nc ) {
    explambda[,c] <- exp(beta0_in[c] + beta1_in[c]*BDI_sim ) # Linear regression to determine the K-Means Cluster the person belongs to
  }
  
  mu <- explambda / rowSums(explambda) # Normalised
  
  y <-  rcat( Np,mu )
  
  
  
  ###

  
  Nc <- 4
  y <- y
  x <- BDI_sim
  zx <- scale(x) # Normalised BDI Scores
  Ntotal <- length(y)
  #Nvar <- ncol(x)
  Nvar <- 1
  
  
  dataList = list(
    y=y,
    x=x,
    Ntotal=Ntotal,
    Nvar=Nvar,
    Nc=Nc
  )
  
  # model
  
  modelString = "
  
  data {
      xm  <- mean(x)
      xsd <-   sd(x)
      for ( i in 1:Ntotal ) {
        zx[i] <- ( x[i] - xm ) / xsd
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
    zbeta[1] <- 0
    
    for ( k in 2:Nc ) {
      zbeta0[k] ~ dnorm(0, 20^(-1/2))
      zbeta[k] ~ dnorm(0, 20^(-1/2))
    }
    
    for ( k in 1:Nc ) {
      beta[k] <- zbeta[k] / xsd
      beta0[k] <- zbeta0[k] - (zbeta[k] * xm / xsd )
    }
   
  }
" # close quote for modelstring
  writeLines(modelString,con="model.txt" )
  
  # initial values for chains
  
  initsList <- function() {
    beta0_inits <- rnorm(5,0,10)
    beta1_inits <- rnorm(5,0,10)
    beta2_inits <- rnorm(5,0,10)
    return( list( beta0 = beta0_inits , beta1=beta1_inits , beta2=beta2_inits ))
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
                      burnin=500 , 
                      sample=500 ,
                      thin=1 ,
                      summarise=FALSE ,
                      plots=FALSE )
  codaSamples = as.mcmc.list( output )
  
  mcmcMat = as.matrix(codaSamples)
  
  paramNames = varnames(codaSamples)
  
  # checks
  
  #autocorr.plot(codaSamples)
  
  ESS = effectiveSize(codaSamples)
  
  
  plot(codaSamples[,"zbeta0[4]"]) # trace and density plots
  
  #rhat <- gelman.diag(codaSamples, multivariate=FALSE) # gelman-rubin statistic (shrink factor)
  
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
  beta0 = array(mcmcMat[,paramNames[substr(paramNames,1,6)=="beta0["]],c(nit,Nc))
  beta = array(mcmcMat[,paramNames[substr(paramNames,1,5)=="beta["]],c(nit,Nc,Nvar))
  
  
  ##
  
  
  exploredat <- array(0,c(100,3,Nvar))
  exploitdat <- array(0,c(100,3,Nvar))
  conservedat <- array(0,c(100,3,Nvar))
  wanderdat <- array(0,c(100,3,Nvar))
  
  for ( c in 1:Nvar ) {
  
  coefx <- seq(from=min(x[,c]),to=max(x[,c]),length=100)
  
  exploit <- matrix(0,nit,100)
  explore <- matrix(0,nit,100)
  conserve <- matrix(0,nit,100)
  wander <- matrix(0,nit,100)
  
  for ( n in 1:nit ) {
  
  exploit[n,] <- exp(beta0[n,1] + sum(beta[n,1,-c]*apply(x[,-c],2,mean,trim=.05)) + beta[n,1,c]*coefx)
  explore[n,] <- exp(beta0[n,2] + sum(beta[n,2,-c]*apply(x[,-c],2,mean,trim=.05)) + beta[n,2,c]*coefx)
  conserve[n,] <- exp(beta0[n,3] + sum(beta[n,3,-c]*apply(x[,-c],2,mean,trim=.05)) + beta[n,3,c]*coefx)
  wander[n,] <- exp(beta0[n,4] + sum(beta[n,4,-c]*apply(x[,-c],2,mean,trim=.05)) + beta[n,4,c]*coefx)
  
  }
  
  all <- exploit + explore + conserve + wander
  
  exploitmean <- apply(exploit/all,2,mean)
  exploitHPD <- HPDinterval(as.mcmc(exploit/all))
  exploitdat[,,c] <- cbind(exploitmean,exploitHPD)
  
  exploremean <- apply(explore/all,2,mean)
  exploreHPD <- HPDinterval(as.mcmc(explore/all))
  exploredat[,,c] <- cbind(exploremean,exploreHPD)
  
  conservemean <- apply(conserve/all,2,mean)
  conserveHPD <- HPDinterval(as.mcmc(conserve/all))
  conservedat[,,c] <- cbind(conservemean,conserveHPD)
  
  wandermean <- apply(wander/all,2,mean)
  wanderHPD <- HPDinterval(as.mcmc(wander/all))
  wanderdat[,,c] <- cbind(wandermean,wanderHPD)
  
  }
  
  
  BDI_dat <- data.frame(c(rep(1,100),rep(2,100),rep(3,100),rep(4,100)),
                        seq(from=min(x[,2]),to=max(x[,2]),length=100),
                        rbind(exploitdat[,,2],exploredat[,,2],conservedat[,,2],wanderdat[,,2]))
  colnames(BDI_dat) <- c("Strategy","BDI","mean","lower","upper")
  BDI_dat$Strategy <- factor(BDI_dat$Strategy,labels=c("Exploit","Explore","Resource conservation","Wander"))
  
  BDIplot <- ggplot() +
    geom_line(data=BDI_dat,aes(x=BDI,y=mean,col=Strategy),linewidth=1) +
    geom_ribbon(data=BDI_dat,aes(x=BDI,ymin=lower,ymax=upper,fill=Strategy),alpha=.2) +
    labs(title = "Depression reduces exploration",x="BDI",y="Inclusion probability") +
    theme_minimal()
  
  ##
  
  brood_dat <- data.frame(c(rep(1,100),rep(2,100),rep(3,100),rep(4,100)),
                        seq(from=min(x[,4]),to=max(x[,4]),length=100),
                        rbind(exploitdat[,,4],exploredat[,,4],conservedat[,,4],wanderdat[,,4]))
  colnames(brood_dat) <- c("Strategy","brood","mean","lower","upper")
  brood_dat$Strategy <- factor(BDI_dat$Strategy,labels=c("Exploit","Explore","Resource conservation","Wander"))
  
  broodplot <- ggplot() +
    geom_line(data=brood_dat,aes(x=brood,y=mean,col=Strategy),linewidth=1) +
    geom_ribbon(data=brood_dat,aes(x=brood,ymin=lower,ymax=upper,fill=Strategy),alpha=.2) +
    labs(title = "Brooding predicts exploitation",x="Brooding",y="Inclusion probability") +
    theme_minimal()
  
  ##
  
  reflect_dat <- data.frame(c(rep(1,100),rep(2,100),rep(3,100),rep(4,100)),
                          seq(from=min(x[,5]),to=max(x[,5]),length=100),
                          rbind(exploitdat[,,5],exploredat[,,5],conservedat[,,5],wanderdat[,,5]))
  colnames(reflect_dat) <- c("Strategy","reflect","mean","lower","upper")
  reflect_dat$Strategy <- factor(BDI_dat$Strategy,labels=c("Exploit","Explore","Resource conservation","Wander"))
  
  reflectplot <- ggplot() +
    geom_line(data=reflect_dat,aes(x=reflect,y=mean,col=Strategy),linewidth=1) +
    geom_ribbon(data=reflect_dat,aes(x=reflect,ymin=lower,ymax=upper,fill=Strategy),alpha=.2) +
    labs(title = "Reflection predicts exploration",x="Reflection",y="Inclusion probability") +
    theme_minimal()
  
  
  # age and anxiety don't predict group membership
  # depressed people less likely to use explore strategy
  # brooding predisposes against exploration, reflection predisposes towards it
  
  library(ggplot2)
  library(ggpubr)
  
  plotdat <- cbind(data,idx)
  plotdat$Strategy <- factor(plotdat$idx, labels = c("Exploit","Explore","Resource conservation","Wander"))
  
  
  ###
  
  Age_violin <- ggplot(plotdat,aes(x=Strategy,y=age,fill=Strategy)) +
    geom_point(aes(col=Strategy),position=position_jitter(width=0.05, height=0.05)) +
    geom_violin(alpha=.5) +
    labs(x="Strategy",y="Age") +
    theme_minimal() +
    theme(axis.text.x=element_blank())
  
  BDI_violin <- ggplot(plotdat,aes(x=Strategy,y=BDI.total,fill=Strategy)) +
    geom_point(aes(col=Strategy),position=position_jitter(width=0.05, height=0.05)) +
    geom_violin(alpha=.5) +
    labs(x="Strategy",y="BDI") +
    theme_minimal() +
    theme(axis.text.x=element_blank())
  
  BAI_violin <- ggplot(plotdat,aes(x=Strategy,y=BAI.total,fill=Strategy)) +
    geom_point(aes(col=Strategy),position=position_jitter(width=0.05, height=0.05)) +
    geom_violin(alpha=.5) +
    labs(x="Strategy",y="BAI") +
    theme_minimal() +
    theme(axis.text.x=element_blank())
  
  SHAPS_violin <- ggplot(plotdat,aes(x=Strategy,y=SHAPS.total,fill=Strategy)) +
    geom_point(aes(col=Strategy),position=position_jitter(width=0.05, height=0.05)) +
    geom_violin(alpha=.5) +
    labs(x="Strategy",y="SHAPS") +
    theme_minimal() +
    theme(axis.text.x=element_blank())
  
  brood_violin <- ggplot(plotdat,aes(x=Strategy,y=brood,fill=Strategy)) +
    geom_point(aes(col=Strategy),position=position_jitter(width=0.05, height=0.05)) +
    geom_violin(alpha=.5) +
    labs(x="Strategy",y="RRS (brood)") +
    theme_minimal() +
    theme(axis.text.x=element_blank())
  
  plotdat$broodreflect <- plotdat$reflect - plotdat$brood
  
  reflect_violin <- ggplot(plotdat,aes(x=Strategy,y=broodreflect,fill=Strategy)) +
    geom_point(aes(col=Strategy),position=position_jitter(width=0.05, height=0.05)) +
    geom_violin(alpha=.5) +
    geom_hline(yintercept=0) +
    labs(x="Strategy",y="RRS (reflect) - RRS (brood)") +
    theme_minimal() +
    theme(axis.text.x=element_blank())
  
  
  ggarrange(BDI_violin,BDIplot,widths=c(1,2),common.legend=TRUE)
  ggarrange(broodplot,reflectplot,common.legend=TRUE)
  
  