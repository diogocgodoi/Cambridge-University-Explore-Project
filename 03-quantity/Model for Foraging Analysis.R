  library(runjags)
  library(coda)

  visitdata_clinical <- read.csv('visitdata_clinical.csv',header=FALSE)
  colnames(visitdata_clinical) <- c("ID","block","trial","y","landmark","cost","distance_all","distance_tree","distance_water","distance_crag")
  
  
  visitdata_control <- read.csv('visitdata_control.csv',header=FALSE)
  colnames(visitdata_control) <- c("ID","block","trial","y","landmark","cost","distance_all","distance_tree","distance_water","distance_crag")
  
  group <- c(rep(1,nrow(visitdata_clinical)),rep(2,nrow(visitdata_control)))
  
  visitdata <- data.frame(group,rbind(visitdata_clinical,visitdata_control))
  
  visitdata$ID[visitdata$group==2] <- visitdata$ID[visitdata$group==2] + max(visitdata$ID[visitdata$group==1])
  
  y <- visitdata$y
  ID <- visitdata$ID
  Np <- max(ID)
  landmark <- visitdata$landmark
  block <- visitdata$block
  trial <- 3*(visitdata$block-1) + visitdata$trial
  cost <- visitdata$cost
  distance <- visitdata$distance_all
  Ntotal <- nrow(visitdata)
  nlandmarks <- cbind(aggregate(landmark==1,by=list(ID,trial),sum),aggregate(landmark==2,by=list(ID,trial),sum)$x,
                      aggregate(landmark==3,by=list(ID,trial),sum)$x)
  colnames(nlandmarks) <- c("ID","trial","ntrees","nwater","ncrag")
  
  ###
  
  valuedata_clinical <- read.csv('valuedata_clinical.csv',header=FALSE)
  colnames(valuedata_clinical) <- c("ID","reward","season","rule","meanvalue1","meanvalue2","meanvalue3","t_alpha1","t_alpha2","t_alpha3",
                                   "t_beta1","t_beta2","t_beta3","choice","steps","points","startpoints","endpoints","rt","rtsd")

  valuedata_control <- read.csv('valuedata_control.csv',header=FALSE)
  colnames(valuedata_control) <- c("ID","reward","season","rule","meanvalue1","meanvalue2","meanvalue3","t_alpha1","t_alpha2","t_alpha3",
                           "t_beta1","t_beta2","t_beta3","choice","steps","points","startpoints","endpoints","rt","rtsd")
  
  group <- c(rep(1,nrow(valuedata_clinical)),rep(2,nrow(valuedata_control)))
  
  valuedata <- data.frame(group,rbind(valuedata_clinical,valuedata_control))
  
  valuedata$ID[valuedata$group==2] <- valuedata$ID[valuedata$group==2] + max(valuedata$ID[valuedata$group==1])
  
  seasongroup <- aggregate(valuedata$reward==valuedata$season,by=list(valuedata$ID),mean)$x
  
  group <- visitdata$group
  
  sets <- rep(rep(c(1,2),9),Np)
  
  ###
  
  acount <- array(0,c(Np,18,3))
  bcount <- array(0,c(Np,18,3))
  trate <- array(0,c(Np,18,3))
  tvisits <- array(0,c(Np,18,3))
  for ( i in 1:Np ) {
    pa <- as.matrix(valuedata[valuedata$ID==i,9:11])
    acount[i,2:18,] <- pa[1:17,]
    pb <- as.matrix(valuedata[valuedata$ID==i,12:14])
    bcount[i,2:18,] <- pb[1:17,]
    trate[i,1:18,] <- pa/(pa+pb)
    tvisits[i,1:18,] <- pa+pb
  }
  
  # calculate alpha / beta
  alpha <- array(1,c(Np,18,3))
  beta <- array(1,c(Np,18,3))
  for ( i in 1:Np ) {
    for ( t in 2:18 ) {
      alpha[i,t,] <- 1 + colSums(acount[i,1:t,])
      beta[i,t,] <- 1 + colSums(bcount[i,1:t,])
    }
  }
  
  
  # calculate parameters
  # rate
  rates = (alpha-1)/(alpha+beta-2)
  rates[is.nan(rates)] <- 0
  
 
  # entropy
  B = gamma(alpha)*gamma(beta)/gamma(alpha+beta)
  H = log(B) - (alpha-1)*digamma(alpha) - (beta-1)*digamma(beta) + (alpha+beta-2)*digamma(alpha+beta)
  expHs <- exp(H)
  expHs[is.nan(expHs)] <- 0
  
  # create vectors of predictors
  
  reward <- rep(0,Ntotal)
  season <- rep(0,Ntotal)
  rule <- rep(0,Ntotal)
  startpoints <- rep(0,Ntotal)
  value <- rep(0,Ntotal)
  rate <- rep(0,Ntotal)
  expH <- rep(0,Ntotal)
  set <- rep(0,Ntotal)
  for ( i in 1:Ntotal ) {
    value[i] <- valuedata$reward[valuedata$ID==ID[i]][trial[i]]
    season[i] <- valuedata$season[valuedata$ID==ID[i]][trial[i]]
    rule[i] <- valuedata$rule[valuedata$ID==ID[i]][trial[i]] == landmark[i]
    startpoints[i] <- valuedata$startpoints[valuedata$ID==ID[i]][trial[i]]
    reward[i] <- alpha[ID[i],trial[i],landmark[i]]
    rate[i] <- rates[ID[i],trial[i],landmark[i]]
    expH[i] <- expHs[ID[i],trial[i],landmark[i]]
    set[i] <- sets[valuedata$ID==ID[i]][trial[i]]
  }
  
  capacity <- rep(0,Ntotal)
  for ( i in 1:Ntotal ) {
    capacity[i] <- valuedata$startpoints[valuedata$ID==ID[i]][trial[i]] >= min(cost[ID==ID[i] & trial==trial[i]])
  }
 
  x <- cbind(rate,expH,value,rule,cost,distance,startpoints)
  zx <- scale(x)
  Nvar <- ncol(zx)
  sets <- rep(c(1,2),nrow(x))
  set <- sets[1:nrow(x)]
  
  
  dataList = list(
    y=y,
    ID=ID,
    zx=zx,
    set=set,
    Ntotal=Ntotal,
    Np=Np,
    Nvar=Nvar,
    capacity=capacity
  )
  
  # model
  
  modelString = "
  
  model {

  for ( i in 1:Ntotal ) {
  
        y[i] ~ dbern( theta[i] )
          
        theta[i] <- ilogit( beta0[ID[i],set[i]] + sum(beta[ID[i],set[i],1:Nvar]*zx[i,1:Nvar])) * capacity[i]
        
    }

    # model parameters

    # priors on coefficients
    for ( j in 1:Np ) { for ( k in 1:2 ) {
    
      beta0[j,k] ~ dnorm(mu0[k] , tau0[k] )
      
      for ( l in 1:Nvar ) {
      
      beta[j,k,l] ~ dnorm(mu[k,l], tau[k,l] )
    
      } 
    }
  }
    
    
    
    for ( k in 1:2 ) {
      mu0[k] ~ dnorm(0,.01)
      tau0[k] ~ dgamma(.001,.001)
      for ( l in 1:Nvar ) {
        mu[k,l] ~ dnorm(0,.01)
        tau[k,l] ~ dgamma(.001,.001)
      }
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
  
  parameters = c( "beta0" , "beta" ," mu0" , "tau0" , "mu" , "tau"
  )
  
  
  output <- run.jags( method="parallel" ,
                      model="model.txt" , 
                      monitor=parameters , 
                      data=dataList ,  
                      #inits=initsList , 
                      n.chains=4 ,
                      adapt=1 ,
                      burnin=1 , 
                      sample=1 ,
                      thin=1 ,
                      summarise=FALSE ,
                      plots=FALSE )
  codaSamples = as.mcmc.list( output )
  
  mcmcMat = as.matrix(codaSamples)
  
  paramNames = varnames(codaSamples)
  
  # checks
  
  #autocorr.plot(codaSamples)
  
  
  plot(codaSamples[,"mu[1]"]) # trace and density plots
  
  #rhat <- gelman.diag(codaSamples, multivariate=FALSE) # gelman-rubin statistic (shrink factor)
  
  #gelman.plot(codaSamples) # plot of shrink factor
  
  
  # Effective sample size
  
  ESS = effectiveSize(codaSamples)
  
  mu_ESS <- ESS[paramNames[substr(paramNames,1,3)=="mu["]]
  beta_ESS <- ESS[paramNames[substr(paramNames,1,5)=="beta["]]
  
  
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
  
  mu0 = array(mcmcMat[,paramNames[substr(paramNames,1,4)=="mu0["]],c(nit,2))
  tau0 = array(mcmcMat[,paramNames[substr(paramNames,1,5)=="tau0["]],c(nit,2))
  mu = array(mcmcMat[,paramNames[substr(paramNames,1,3)=="mu["]],c(nit,2,Nvar))
  tau = array(mcmcMat[,paramNames[substr(paramNames,1,4)=="tau["]],c(nit,2,Nvar))
  
  beta0 = array(mcmcMat[,paramNames[substr(paramNames,1,5)=="beta0"]],c(nit,Np,2))
  beta = array(mcmcMat[,paramNames[substr(paramNames,1,5)=="beta["]],c(nit,Np,2,Nvar))
  
  coefslow <- matrix(0,Np,Nvar)
  for ( c in 1:Nvar ) {
    coefslow[,c] <- apply(beta[,,1,c]/sd(x[,c]),2,mean)
  }
  
  coefshigh <- matrix(0,Np,Nvar)
  for ( c in 1:Nvar ) {
    coefshigh[,c] <- apply(beta[,,2,c]/sd(x[,c]),2,mean)
  }
  
  coefsdif <- apply(beta[,,2,] - beta[,,1,],c(2,3),mean)
  colnames(coefsdif) <- c("drate","dentropy","drule","dcost","ddistance","dstartpoints")
  
  #zcoefs <- cbind(apply(beta,c(2,3),mean))
  colnames(coefslow) <- c("lrate","lentropy","lvalue","lrule","lcost","ldistance","lstartpoints")
  colnames(coefshigh) <- c("hrate","hentropy","hvalue","hrule","hcost","hdistance","hstartpoints")
  
  coefs <- cbind(coefslow,coefshigh)
  
  ICC(coefs[,c(1,8)])
  ICC(coefs[,c(2,9)])
  ICC(coefs[,c(3,10)])
  ICC(coefs[,c(4,11)])
  ICC(coefs[,c(5,12)])
  ICC(coefs[,c(6,13)])
  ICC(coefs[,c(7,14)])
  
  library("irr")
  icc(coefs[,c(2,9)], model = "twoway",
      type = "agreement", unit = "single")
  
  ###
  
  demos_clinical <- read.csv("clinical demographics.csv")[,1:8]
  
  demos_control <- read.csv("control demographics.csv")[1:40,1:6]
  demos_control$MDE. <- rep('N',40)
  demos_control$PDD <- rep('N',40)
  
  demographics <- rbind(demos_clinical,demos_control)
  
  qus <- read.csv("summed_questionnaire_data.csv")
  
  dat <- data.frame(demographics[,2:8],qus[2:6],coefs)
  dat$gender <- factor(dat$gender=="M")
  dat$medication <- factor(dat$medication!="N")
  dat$video.games <- factor(dat$video.games!="N")
  
  
  ###
  
  fullqu_clin <- read.csv("clinical_questionnaire_data.csv")
  fullqu_cont <- read.csv("control_questionnaire_data.csv")
  fullqu <- rbind(fullqu_clin,fullqu_cont)
  
  dat$brood <- fullqu$rrs1 + fullqu$rrs3 + fullqu$rrs6 + fullqu$rrs7 + fullqu$rrs8
  dat$reflect <- fullqu$rrs2 + fullqu$rrs4 + fullqu$rrs5 + fullqu$rrs9 + fullqu$rrs10
  
  ###
  
  summary(lm(dentropy~BAI.total+BDI.total,dat))
  
  summary(lm(dcost~BAI.total + BDI.total,dat))
  
  preward <- apply(beta0,c(2,3),mean)
  rewarddif <- preward[,2]-preward[,1]
  
  summary(lm(rewarddif~ BDI.total + brood,dat))
  
  
  cap <- aggregate(capacity,by=list(trial,ID),mean)$x
  ptrial <- rep(1:18,Np)
  dat$totalwin <- valuedata$endpoints[ptrial==18]
  dat$steps <- aggregate(valuedata$steps,by=list(valuedata$ID),sum)$x
  dat$forcedrest <- aggregate(as.numeric(valuedata$choice==1 & cap==0),by=list(valuedata$ID),sum)$x
  dat$chosenrest <- aggregate(as.numeric(valuedata$choice==1 & cap==1),by=list(valuedata$ID),sum)$x
  
  
  write.csv(dat,"forage_data.csv")
  
  ###
  
  write.csv(aggregate(capacity,by=list(trial,ID),mean),"capacity_data.csv")
  
  ###
  
  # model fit
  
  ns <- 1000
  
  Ly <- matrix(0,ns,Ntotal)
  
  rands <- sample(nit,ns)
  
  for ( i in 1:Ntotal ) { for ( n in 1:ns ) {
    
    theta <- 1/(1+exp(-( beta0[rands[n],ID[i]] + sum(beta[rands[n],ID[i],1:Nvar]*zx[i,1:Nvar]) ) ) ) * capacity[i]
    
    Ly[n,i] <- y[i]*theta + (1-y[i])*(1-theta)
    
  } }
  
  adjLy <- Ly[,capacity==1]
  
  alog_lik <- log(adjLy)
  
  
  # conditional WAIC
  
  lppd <- sum(log(apply(adjLy,2,mean)))
  
  vtheta <- sum(apply(log(adjLy),2,var))
  
  singleWAIC <- -2*(lppd - vtheta)
  
  
  ###
  
  # stan stuff
  
  library(loo)
  
  single_waic <- waic(alog_lik)
  
  single_loo <- loo(alog_lik)
  
  