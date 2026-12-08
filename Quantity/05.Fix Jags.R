library(dplyr)
library(ggplot2)
library(coda)
library(purrr)
library(tidyr)

setwd("U:/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses")

rename_jags_indices <- function(x) { # Rename columns
  
  new_names <- colnames(x)
  
  new_names <- sapply(new_names, function(nm) {
    
    # remove trailing dot
    nm <- sub("\\.$", "", nm)
    
    # extract numeric indices
    parts <- strsplit(nm, "\\.")[[1]]
    
    if (length(parts) == 1) {
      return(nm)
    }
    
    base <- parts[1]
    idx  <- parts[-1]
    
    paste0(base, "[", paste(idx, collapse = ","), "]")
  })
  
  colnames(x) <- new_names
  x
}

mcmcMat <- read.csv("Quantity/Output/jags_samples.csv", row.names = 1)

Nvar <- read.csv("Quantity/jags_data/Nvar.csv", row.names = 1)

Np <- read.csv("Quantity/jags_data/Np.csv", row.names = 1)

mcmcMat <- rename_jags_indices(mcmcMat)

mcmcMat <- mcmcMat[, colnames(mcmcMat) != "X", drop = FALSE]

n.chains <- 4
n.iter   <- nrow(mcmcMat) / n.chains

chains <- lapply(1:n.chains, function(i) {
  
  rows <- ((i - 1) * n.iter + 1):(i * n.iter)
  
  mcmc(
    mcmcMat[rows, ],
    start = 1,
    thin = 1
  )
})

codaSamples <- mcmc.list(chains)

paramNames = varnames(codaSamples)

# checks

#autocorr.plot(codaSamples)


#plot(codaSamples[,"beta[149,2]"]) # trace and density plots

rhat <- gelman.diag(codaSamples, multivariate=FALSE) # gelman-rubin statistic (shrink factor)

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

write.csv(summary,"Quantity/Output/summary.csv")

### Rename Summary

# Clean up summary matrix
colnames(summary) <- summary[1, ]
summary           <- summary[-1, ]
rownames(summary) <- summary[, 1]
summary           <- summary[, -1]

# Lookups
conversion_sheet <- read.csv("Quantity/Output/conversion_sheet.csv")
var_names        <- c("rate", "expH", "rule", "value", "cost", "distance", "startpoints")
id_lookup        <- setNames(as.character(conversion_sheet$id),
                             as.character(conversion_sheet$num))

rnames <- rownames(summary)

# 1. Replace JAGS participant indices with true IDs in beta rows
is_beta <- grepl("^beta\\[([0-9]+),", rnames)

rnames[is_beta] <- sapply(rnames[is_beta], function(nm) {
  jags_id <- regmatches(nm, regexec("^beta\\[([0-9]+),", nm))[[1]][2]
  true_id <- id_lookup[jags_id]
  if (is.na(true_id)) return(nm)
  sub(paste0("^beta\\[", jags_id, ","), paste0("beta[", true_id, ","), nm)
})

# 2. Replace numeric variable indices with names
for (k in seq_along(var_names)) {
  rnames <- sub(paste0(",", k, "\\]"),   paste0(",", var_names[k], "]"), rnames)
  rnames <- sub(paste0("\\[", k, "\\]"), paste0("[", var_names[k], "]"), rnames)
}

rownames(summary) <- rnames

for (var_num in 1:7) { # Rename Variables Names
  true_var <- var_names[var_num]
  
  rnames <- gsub(paste0(",", var_num, "\\]"), paste0(",", true_var, "\\]"), rnames) # Replace that ID with true ID
  
  rnames <- gsub(paste0("\\[", var_num, "\\]"), paste0("\\[", true_var, "\\]"), rnames) # Replace that ID with true ID
  
}

rownames(summary) <- rnames

### Verticalise appropriate variables

ptc_measures <- summary[grepl("beta\\[", rnames), 1]

group_measures <- summary[!grepl("beta\\[", rnames), ]
write.csv(group_measures, "Quantity/Output/group_level_foraging_measures.csv") # Save Group_level foraging estimates

participant_measures <- data.frame(
  parameter = names(ptc_measures),
  value = as.numeric(ptc_measures)
) %>%
  mutate(parameter = gsub("^beta\\[|\\]$", "", parameter)) %>%
  tidyr::separate(parameter, into = c("participant_id", "measure"), sep = ",") %>%
  pivot_wider(names_from = measure, values_from = value)

# nit = nrow(mcmcMat) # number of iterations in sample
# 
# mu0 = array(mcmcMat[,paramNames[substr(paramNames,1,4)=="mu0["]],c(nit,2))
# tau0 = array(mcmcMat[,paramNames[substr(paramNames,1,5)=="tau0["]],c(nit,2))
# mu = array(mcmcMat[,paramNames[substr(paramNames,1,3)=="mu["]],c(nit,2,Nvar))
# tau = array(mcmcMat[,paramNames[substr(paramNames,1,4)=="tau["]],c(nit,2,Nvar))
# 
# beta0 = array(mcmcMat[,paramNames[substr(paramNames,1,5)=="beta0"]],c(nit,Np,2))
# beta = array(mcmcMat[,paramNames[substr(paramNames,1,5)=="beta["]],c(nit,Np,2,Nvar))
# 
# coefsdif <- apply(beta[,2,] - beta[,1,],c(2,3),mean)
# colnames(coefsdif) <- c("drate","dentropy","drule","dcost","ddistance","dstartpoints")
# 
# #zcoefs <- cbind(apply(beta,c(2,3),mean))
# colnames(coefshigh) <- c("hrate","hentropy","hvalue","hrule","hcost","hdistance","hstartpoints")
# 
# coefs <- cbind(coefslow,coefshigh)
# 
# ICC(coefs[,c(1,8)])
# ICC(coefs[,c(2,9)])
# ICC(coefs[,c(3,10)])
# ICC(coefs[,c(4,11)])
# ICC(coefs[,c(5,12)])
# ICC(coefs[,c(6,13)])
# ICC(coefs[,c(7,14)])
# 
# library("irr")
# icc(coefs[,c(2,9)], model = "twoway",
#     type = "agreement", unit = "single")

### Demographics

demographics_questionnaires <- read.csv("Quantity/Output/demographics_questionnaires.csv")

participant_measures$participant_id <- as.integer(participant_measures$participant_id)

forage_data <- left_join(demographics_questionnaires, participant_measures, by= "participant_id") %>% select(-X)

write.csv(forage_data,"U:/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/Output/forage_data.csv")

###

#preward <- apply(beta0,c(2,3),mean)

capacity <- read.csv("Quantity/Output/capacity_sheet.csv")


