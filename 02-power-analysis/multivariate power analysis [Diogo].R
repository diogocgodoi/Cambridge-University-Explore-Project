.libPaths(c("~/R/library", .libPaths()))

library(dplyr)
library(ggplot2)
library(runjags)
library(coda)
library(MASS)
library(LaplacesDemon)
library(ggpubr)


#runjags.options(jagspath = "/home/dg04/local/jags/bin/jags")
runjags.options(jagspath = "C:/Users/dg04/Documents/JAGS/x64/bin")
setwd("U:/foraging task/Power Analysis")

idx <- (read.csv("cluster_idx.csv")$x)
data <- read.csv("forage_data.csv")
  
  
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
    
  Np_in <- 300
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
  for ( c in 1:Nc ) { # Simulate variables through a multivariate normal dist, for each cluster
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
  
  

  ## The beta variables for each predictor for each group
  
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
    return( list( beta0 = beta0_inits , beta1=beta1_inits , beta2=beta2_inits, beta3=beta3_inits, beta4 = beta4inits, beta5 = beta5inits))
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
  
  # create summary
  
  summary = c("effect","mean","sd","HDI_low","HDI_high")
  
  for ( p in 1:length(paramNames) ) {
    param = mcmcMat[,paramNames[p]]
    stats = c(mean(param),sd(param),HPDinterval(as.mcmc(param), prob=0.95)[1:2])
    row = c(paramNames[p], stats)
    summary = rbind(summary,row)
  }
  
  write.csv(summary,"summary.csv")  
  

  
  ## Extra
  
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
  
  ##
  
  Age_dat <- data.frame(c(rep(1,100),rep(2,100),rep(3,100),rep(4,100)),
                        seq(from=min(x[,1]),to=max(x[,1]),length=100),
                        rbind(exploitdat[,,1],exploredat[,,1],conservedat[,,1],wanderdat[,,1]))
  colnames(Age_dat) <- c("Strategy","Age","mean","lower","upper")
  Age_dat$Strategy <- factor(Age_dat$Strategy,labels=c("Exploit","Explore","Resource conservation","Wander"))
  
  Ageplot <- ggplot() +
    geom_line(data=Age_dat,aes(x=Age,y=mean,col=Strategy),linewidth=1) +
    geom_ribbon(data=Age_dat,aes(x=Age,ymin=lower,ymax=upper,fill=Strategy),alpha=.2) +
    labs(title = "Age reduces exploration",x="Age",y="Inclusion probability") +
    theme_minimal()
  
  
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
  
  BAI_dat <- data.frame(c(rep(1,100),rep(2,100),rep(3,100),rep(4,100)),
                        seq(from=min(x[,3]),to=max(x[,3]),length=100),
                        rbind(exploitdat[,,3],exploredat[,,3],conservedat[,,3],wanderdat[,,3]))
  colnames(BAI_dat) <- c("Strategy","BAI","mean","lower","upper")
  BAI_dat$Strategy <- factor(BAI_dat$Strategy,labels=c("Exploit","Explore","Resource conservation","Wander"))
  
  BAIplot <- ggplot() +
    geom_line(data=BAI_dat,aes(x=BAI,y=mean,col=Strategy),linewidth=1) +
    geom_ribbon(data=BAI_dat,aes(x=BAI,ymin=lower,ymax=upper,fill=Strategy),alpha=.2) +
    labs(title = "Anxiety increases exploration",x="BAI",y="Inclusion probability") +
    theme_minimal()
  
  ##
  
  brood_dat <- data.frame(c(rep(1,100),rep(2,100),rep(3,100),rep(4,100)),
                          seq(from=min(x[,4]),to=max(x[,4]),length=100),
                          rbind(exploitdat[,,4],exploredat[,,4],conservedat[,,4],wanderdat[,,4]))
  colnames(brood_dat) <- c("Strategy","brood","mean","lower","upper")
  brood_dat$Strategy <- factor(brood_dat$Strategy,labels=c("Exploit","Explore","Resource conservation","Wander"))
  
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
  reflect_dat$Strategy <- factor(reflect_dat$Strategy,labels=c("Exploit","Explore","Resource conservation","Wander"))
  
  reflectplot <- ggplot() +
    geom_line(data=reflect_dat,aes(x=reflect,y=mean,col=Strategy),linewidth=1) +
    geom_ribbon(data=reflect_dat,aes(x=reflect,ymin=lower,ymax=upper,fill=Strategy),alpha=.2) +
    labs(title = "Reflection predicts exploration",x="Reflection",y="Inclusion probability") +
    theme_minimal()
  
  
  # age and anxiety don't predict group membership
  # depressed people less likely to use explore strategy
  # brooding predisposes against exploration, reflection predisposes towards it
  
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
  
  summary = c("effect","mean","sd","HDI_low","HDI_high")
  
  for ( p in 1:length(paramNames) ) {
    param = mcmcMat[,paramNames[p]]
    stats = c(mean(param),sd(param),HPDinterval(as.mcmc(param), prob=0.95)[1:2])
    row = c(paramNames[p], stats)
    summary = rbind(summary,row)
  }
  
  summary <- as.data.frame(summary)
  colnames(summary) <- summary[1,]
  summary <- summary[-1,]

  
  # In working
  
  ggplot(summary[5:8, ],
         aes(y = effect, x = mean, xmin = HDI_low, xmax = HDI_high)) +
    geom_pointrange(aes(col = Strategy)) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    labs(y = "Strategy", x = "Age Effect (Standardised Beta)") +
    theme_minimal()
  
  
  
  ggarrange(Age_violin,Ageplot,widths=c(1,2),common.legend=TRUE)
  ggarrange(BDI_violin,BDIplot,widths=c(1,2),common.legend=TRUE)
  ggarrange(BAI_violin,BAIplot,widths=c(1,2),common.legend=TRUE)
  ggarrange(brood_violin,broodplot,widths=c(1,2),common.legend=TRUE)
  ggarrange(reflect_violin,reflectplot,widths=c(1,2),common.legend=TRUE)
  
  ggarrange(broodplot,reflectplot,common.legend=TRUE)
 
  
  

  
  