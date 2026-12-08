library(dplyr)
library(runjags)
library(coda)
library(purrr)
library(tidyverse)

#datapath <- "U:/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Results" # Set to Where the data is.
datapath <- "/home/dg04/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Results"
setwd(datapath) 

#df_summary <- read.csv("U:/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/Output/total_summary_data.csv")
df_summary <- read.csv("/home/dg04/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/Output/total_summary_data.csv")

df_quantity <- df_summary %>% filter(reward == "high" | reward == "low") %>% 
  filter(!participant_id %in% c(54430, 54283)) # Extract quanitity participants

id_numbers <- sort(unique(df_quantity$participant_id))

# Read Visit and Environment data and extract quantity IDs

#value_raw <- read.csv("U:/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/Output/total_value_data.csv") |>
value_raw <- read.csv("/home/dg04/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/Output/total_value_data.csv") |>
  dplyr::semi_join(
    data.frame(participant_id = id_numbers),
    by = "participant_id"
  )%>% filter(!participant_id %in% c(54430, 54283))

#environment_raw <- read.csv("U:/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/Output/total_visit_data.csv") %>% 
environment_raw <- read.csv("/home/dg04/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/Output/total_visit_data.csv") |>
  dplyr::semi_join(
    data.frame(participant_id = id_numbers),
    by = "participant_id"
  )%>% filter(!participant_id %in% c(54430, 54283))

total_visit_data <- data.frame()
total_value_data <- data.frame()

alpha <- matrix()
beta <- matrix()

Np <- length(id_numbers) # Number of Participants

for (pidx in id_numbers) {
  
  environment_pidx <- environment_raw |> filter(participant_id %in% pidx)
  
  visit_data <- data.frame(
    ID = environment_pidx$participant_id,
    block = environment_pidx$block,
    trial = environment_pidx$trial,
    y = environment_pidx$y,
    landmark = environment_pidx$landmark,
    cost = environment_pidx$distanceFromStart,
    dispersion = environment_pidx$meanObjectDispersion,
    environment_id = environment_pidx$environment_id
  )
  
  
  sum_data <- df_quantity |>
    filter(participant_id %in% pidx)
  
  reward <- as.numeric(factor(sum_data$reward, levels = c("low", "high"))) - 1
  season <- as.numeric(factor(sum_data$season, levels = c("winter", "summer"))) - 1
  rule   <- as.numeric(factor(sum_data$rule,   levels = c("tree", "water", "elevation")))
  
  print(pidx)
  
  value_data <- cbind(
    rep(pidx, 18),
    reward, season, rule,
    sum_data$startingEnergy,
    sum_data |> select(alphaTrees, alphaCrag, alphaWater, betaTrees, betaCrag, betaWater)
  )
  colnames(value_data) <- c("ID", "reward", "season", "rule", "startpoints",
                            "alphaTrees", "alphaCrag", "alphaWater",
                            "betaTrees", "betaCrag", "betaWater")
  
  total_visit_data <- bind_rows(total_visit_data, visit_data)
  total_value_data <- bind_rows(total_value_data, value_data)
}

# calculate alpha / beta

acount <- array(0,c(Np,18,3))
bcount <- array(0,c(Np,18,3))
trate <- array(0,c(Np,18,3))
tvisits <- array(0,c(Np,18,3))

ids <- unique(total_value_data$ID)

for ( i in seq_along(ids) ) {
  
  id <- ids[i]
  
  pa <- as.matrix(total_value_data[total_value_data$ID==id,c("alphaTrees" ,"alphaWater","alphaCrag")])
  acount[i,2:18,] <- pa[1:17,]
  pb <- as.matrix(total_value_data[total_value_data$ID==id,c("betaTrees" ,"betaWater", "betaCrag")])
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

# Calculate Rates

rates = (alpha-1)/(alpha+beta-2)
rates[is.nan(rates)] <- 0

# entropy
B = gamma(alpha)*gamma(beta)/gamma(alpha+beta)
H = log(B) - (alpha-1)*digamma(alpha) - (beta-1)*digamma(beta) + (alpha+beta-2)*digamma(alpha+beta)
expHs <- exp(H)
expHs[is.nan(expHs)] <- 0


# Defining variables using the total number of observations.

y <- total_visit_data$y
ID <- total_visit_data$ID
Np <- length(id_numbers) # Number of participants in visit_data
landmark <- total_visit_data$landmark # Vector of what each landmark is
block <- total_visit_data$block # Vector of what each block is
trial <- total_visit_data$trial # Vector of the total trial number
cost <- total_visit_data$cost # Vector of mean distances from origin
distance <- total_visit_data$dispersion # Vector of mean dispersion of objects 
Ntotal <- nrow(total_visit_data) # Number of total observations (environments) 
anlandmarks <- cbind(aggregate(landmark==1,by=list(ID,trial),sum),aggregate(landmark==2,by=list(ID,trial),sum)$x,
                    aggregate(landmark==3,by=list(ID,trial),sum)$x) # Number of each landmark encountered in each environment (vector)
colnames(anlandmarks) <- c("ID","trial","ntrees","nwater","ncrag")


# Creating Predictor Vectors for each single move by applying trial by trial specifications to the moves

reward <- rep(0,Ntotal)
season <- rep(0,Ntotal)
rule <- rep(0,Ntotal)
startpoints <- rep(0,Ntotal)
value <- rep(0,Ntotal)
rate <- rep(0,Ntotal)
expH <- rep(0,Ntotal)

ID_map <- setNames(1:length(id_numbers), id_numbers)

for ( i in 1:Ntotal ) {
  idx <- ID_map[as.character(ID[i])]
  
  value[i] <- total_value_data$reward[total_value_data$ID==ID[i]][trial[i]]
  season[i] <- total_value_data$season[total_value_data$ID==ID[i]][trial[i]]
  rule[i] <- total_value_data$rule[total_value_data$ID==ID[i]][trial[i]] == landmark[i]
  startpoints[i] <- total_value_data$startpoints[total_value_data$ID==ID[i]][trial[i]]
  reward[i] <- alpha[idx, trial[i], landmark[i]]
  rate[i] <- rates[idx, trial[i], landmark[i]]
  expH[i] <- expHs[idx, trial[i], landmark[i]]
  
  print(paste0("Long format transfrom ", i))
}



capacity <- rep(0,Ntotal)

for ( i in 1:Ntotal ) { # Check if person has enough energy to move to the next square
  capacity[i] <- total_value_data$startpoints[total_value_data$ID==ID[i]][trial[i]] >= min(cost[ID==ID[i] & trial==trial[i]])
  print(paste0("Capacity Participant: ", i))
  }


x <- cbind(rate,expH,value, rule, cost,distance,startpoints) # Vector with all the predictors
zx <- scale(x) # Scale around 0 
Nvar <- ncol(zx) # How many predictors we have

ID_map <- setNames(1:length(unique(ID)), sort(unique(ID)))
ID_jags <- ID_map[as.character(ID)]

# Data to be passed on to the Baysean Model

Np <- length(id_numbers)

dataList = list(
  y=y, # Whether a given reward was visited or not
  ID=ID_jags, # Vector with total observations per ID
  zx=zx, # Variables of Scaled Predictors
  Ntotal=Ntotal, # Total observations
  Np=length(id_numbers),# Number of participants
  Nvar=Nvar, # Number of predictors
  capacity=capacity # Whether the person has enough capacity to reach the first landmark
)

# Loop over list elements
for (name in names(dataList)) {
  
  obj <- dataList[[name]]
  
  # Convert scalars to data.frame
  if (length(obj) == 1) {
    obj <- data.frame(value = obj)
  }
  
  # Convert vectors
  if (is.vector(obj)) {
    obj <- data.frame(obj)
  }
  
  # Write CSV
  write.csv(
    obj,
    file = file.path("/home/dg04/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/jags_data/", paste0(name, ".csv")),
    row.names = FALSE
  )
  
  print(paste0("Saved: ", name, ".csv"))
}


conversion_sheet <- data.frame(id = id_numbers, 
                               num = seq(1:length(id_numbers)))

write.csv(conversion_sheet, "/home/dg04/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/Output/conversion_sheet.csv")

capacity_sheet <- aggregate(capacity, by = list(trial, ID), mean)

colnames(capacity_sheet) <- c("Trial", "participant_id", "capacity")

write.csv(capacity_sheet, "/home/dg04/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/Output/capacity_sheet.csv")

print("Done with Preparation!")




# #### Stopped here
# 
# # model
# 
# modelString = "
#   
#   model {
# 
#   for ( i in 1:Ntotal ) {
#   
#         y[i] ~ dbern( theta[i] )
#           
#         theta[i] <- ilogit( beta0[ID[i]] + sum(beta[ID[i],1:Nvar]*zx[i,1:Nvar])) * capacity[i]
#         
#     }
# 
#     # model parameters
# 
#     # priors on coefficients
#     for ( j in 1:Np ) { 
#     
#       beta0[j] ~ dnorm(mu0 , tau0 )
#       
#       for ( k in 1:Nvar ) {
#       
#       beta[j,k] ~ dnorm(mu[k], tau[k] )
#     
#       } 
#     }
#     
#     
#     mu0 ~ dnorm(0,.01)
#     tau0 ~ dgamma(.001,.001)
#     
#     for ( k in 1:Nvar ) {
#     mu[k] ~ dnorm(0,.01)
#     tau[k] ~ dgamma(.001,.001)
#     }
#    
#    
#   }
# " 
# setwd(datapath) # Set to Where the data is.
# 
# 
# # close quote for modelstring
# writeLines(modelString,con="model.txt" )
# 
# # initial values for chains
# 
# initsList <- function() {
#   beta0_inits <- rnorm(Np, 0, 1)                  # participant intercepts
#   beta_inits  <- matrix(rnorm(Np * Nvar, 0, 1), nrow = Np, ncol = Nvar)
#   mu0_inits   <- rnorm(1, 0, 1)
#   tau0_inits  <- rgamma(1, 1, 1)                  # must be positive
#   mu_inits    <- rnorm(Nvar, 0, 1)
#   tau_inits   <- rgamma(Nvar, 1, 1)
#   
#   list(
#     beta0 = beta0_inits,
#     beta  = beta_inits,
#     mu0   = mu0_inits,
#     tau0  = tau0_inits,
#     mu    = mu_inits,
#     tau   = tau_inits,
#     .RNG.name = "base::Mersenne-Twister",
#     .RNG.seed = sample.int(1e6,1)
#   )
# }
# 
# parameters = c( "beta0" , "beta" ,"mu0" , "tau0" , "mu" , "tau"
# )
# 
# # --------------
# # Bayesian Model
# # --------------
# 
# output <- run.jags( method="parallel" ,
#                     model="model.txt" , 
#                     monitor=parameters , 
#                     data=dataList ,  
#                     inits=initsList , 
#                     n.chains=4 ,
#                     adapt=200 ,
#                     burnin=200 , 
#                     sample=200 ,
#                     thin=1 ,
#                     summarise=FALSE ,
#                     plots=FALSE )
# 
# codaSamples <- as.mcmc.list(output)  # add this back
# mcmcMat <- as.matrix(codaSamples)
# write.csv(mcmcMat, "U:/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/jags_samples.csv")
