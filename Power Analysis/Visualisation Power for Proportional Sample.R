
setwd("U:/Desktop/01. Projects/Foraging Task/03. Analysis/Power Analysis")
library(ggplot2)
library(dplyr)
library(plotly)

summary_iterations <- read.csv("summary_iterations_proportions")



summary_iterations$Strategy <- rep(0, nrow(summary_iterations))
summary_iterations$MH_Outcome <- rep(0, nrow(summary_iterations))

summary_iterations <- summary_iterations[
  grepl("zbeta", summary_iterations$effect),
]

for (i in 1:nrow(summary_iterations)) {
  effect_name <- summary_iterations$effect[i]
  
  # Assign Strategy based on cluster
  if (grepl("beta\\[1,", effect_name)) {   
    summary_iterations$Strategy[i] <- "Exploiter"
  } else if (grepl("beta\\[2,", effect_name)) {
    summary_iterations$Strategy[i] <- "Explorer"
  } else if (grepl("beta\\[3,", effect_name)) {
    summary_iterations$Strategy[i] <- "Resource Conserver"
  } else if (grepl("beta\\[4,", effect_name)) {  
    summary_iterations$Strategy[i] <- "Wanderer"
  } else {
    summary_iterations$Strategy[i] <- NA
  }
  
  # Assign MH_Outcome based on variable index
  if (grepl(",1\\]", effect_name)) {   
    summary_iterations$MH_Outcome[i] <- "Age"
  } else if (grepl(",2\\]", effect_name)) {
    summary_iterations$MH_Outcome[i] <- "BDI"
  } else if (grepl(",3\\]", effect_name)) {
    summary_iterations$MH_Outcome[i] <- "BAI"
  } else if (grepl(",4\\]", effect_name)) {  
    summary_iterations$MH_Outcome[i] <- "Brood"
  } else if (grepl(",5\\]", effect_name)) {  
    summary_iterations$MH_Outcome[i] <- "Reflect"
  } else {
    summary_iterations$MH_Outcome[i] <- NA
  }
  
}

summary_iterations <- summary_iterations[!is.na(summary_iterations$MH_Outcome), ]

summary_iterations <- dplyr::select(summary_iterations, -effect)

head(summary_iterations)




### Create Line Plot

 line_plot <- ggplot(summary_iterations %>% filter(MH_Outcome =="BDI"), 
       aes(x = NumberPart, y = mean, colour = Strategy, fill = Strategy, group = Strategy)) + 

  # Ribbon for HDI
  geom_ribbon(aes(ymin = HDI_low, ymax = HDI_high), 
              alpha = 0.2, colour = NA) +

  # Mean line
  geom_line(aes(y=mean),linewidth = 1, alpha = 0.8) +

  # Labels
  labs(
    title = "Beta Effect Sizes with 95% CI (Cluster Analysis)",
    x = "Number of Participants",
    y = "Effect",
    colour = "Strategy",
    fill = "Strategy"
  ) +

  # Y-limits
  coord_cartesian(ylim = c(-1, 1)) +

  # Minimal theme
  theme_minimal() +
  theme(legend.position = "right") +

  # Facet by MH_Outcome
  facet_wrap(~ MH_Outcome)

 
 
 
 ### Create Linear Regression Plot 1
 
 

# Compute lm line per Strategy + MH_Outcome
summary_lines_1 <- summary_iterations %>%
  group_by(Strategy, MH_Outcome) %>%
  do({
    model <- lm(mean ~ NumberPart, data = .)
    data.frame(
      NumberPart = .$NumberPart,
      mean_lm = predict(model, newdata = data.frame(NumberPart = .$NumberPart)),
      HDI_low = .$HDI_low,
      HDI_high = .$HDI_high
    )
  })

 regression_1 <- ggplot(summary_lines_1, aes(x = NumberPart, y = mean_lm, colour = Strategy, fill = Strategy, group = Strategy)) +
  
  # HDI ribbon
  geom_ribbon(aes(ymin = HDI_low, ymax = HDI_high), alpha = 0.3, colour = NA) +
  
  # Regression line (lm)
  geom_line(linewidth = 1.5, alpha = 0.8) +
  
  # Reference lines
  geom_hline(yintercept = c(-0.5, 0.5), linetype = "dashed", colour = "grey50") +
  
  labs(
    title = "Bayesian Proportional Cluster Power Analysis (Regression)",
    x = "Number of Participants",
    y = "Effect",
    colour = "Strategy",
    fill = "Strategy"
  ) +
  
  coord_cartesian(ylim = c(-1, 01)) +
  theme_minimal() +
  theme(legend.position = "right") +
  facet_wrap(~ MH_Outcome)
 
 
 
 ### Create Linear Regression Plot 2
 
  

  summary_lines <- summary_iterations %>%
  group_by(Strategy, MH_Outcome) %>%
  do({
    df <- .
    # Fit lm to mean, HDI_low, HDI_high
    lm_mean <- lm(mean ~ NumberPart, data = df)
    lm_low  <- lm(HDI_low ~ NumberPart, data = df)
    lm_high <- lm(HDI_high ~ NumberPart, data = df)
    
    data.frame(
      NumberPart = df$NumberPart,
      mean_lm    = predict(lm_mean, newdata = df),
      HDI_low_lm = predict(lm_low, newdata = df),
      HDI_high_lm= predict(lm_high, newdata = df)
    )
  })
  
  

# Plot
 regression_2 <- ggplot(summary_lines, aes(x = NumberPart, y = mean_lm, colour = Strategy, fill = Strategy, group = Strategy)) +
  
  # Regression ribbon using predicted HDI
  geom_ribbon(aes(ymin = HDI_low_lm, ymax = HDI_high_lm), alpha = 0.3, colour = NA) +
  
  # Regression line
  geom_line(linewidth = 1.5, alpha = 0.8) +
  
  # Reference lines
  geom_hline(yintercept = c(-0.5, 0.5), linetype = "dashed", colour = "grey50") +
  
  labs(
    title = "Bayesian Proportional Cluster Power Analysis (Regression All)",
    x = "Number of Participants",
    y = "Effect",
    colour = "Strategy",
    fill = "Strategy"
  ) +
  
  coord_cartesian(ylim = c(-1, 1)) +
  theme_minimal() +
  theme(legend.position = "right") +
  facet_wrap(~ MH_Outcome)


  
  
  ### Boundary Calculations
  
  
  summary_iterations$Boundary <- rep(0, nrow(summary_iterations))
  
  for (i in 1:nrow(summary_iterations)) {
    effect_name <- summary_iterations$effect[i]
    
    if (summary_iterations$mean[i] < 0) {   
      summary_iterations$Boundary[i] <- summary_iterations$HDI_high[i]
    } else if (summary_iterations$mean[i] > 0) {
      summary_iterations$Boundary[i] <- summary_iterations$HDI_low[i]
    }
  }
  
  
  ### Boundary Line
  
  boundary_line <- ggplot(summary_iterations, 
         aes(x = NumberPart, y = Boundary, colour = Strategy, fill = Strategy, group = Strategy)) + 
    
    # Mean line
    geom_line(aes(y=mean),linewidth = 1, alpha = 0.8) +
    
    # Horizontal reference lines
    geom_hline(yintercept = c(-0.5, 0.5),
               linetype = "dashed",
               colour = "grey50") +
    
    # Labels
    labs(
      title = "Bayesian Proportional Cluster Power Analysis (Boundary Line)",
      x = "Number of Participants",
      y = "Boundary of effect",
      colour = "Strategy",
      fill = "Strategy"
    ) +
    
    # Y-limits
    coord_cartesian(ylim = c(-1, 1)) +
    
    # Minimal theme
    theme_minimal() +
    theme(legend.position = "right") +
    
    # Facet by MH_Outcome
    facet_wrap(~ MH_Outcome)

  
  
  ### Boundary Regression

  
  summary_boundaries <- summary_iterations %>%
    group_by(Strategy, MH_Outcome) %>%
    do({
      model <- lm(Boundary ~ NumberPart, data = .)
      data.frame(
        NumberPart = .$NumberPart,
        boundary_lm = predict(model, newdata = data.frame(NumberPart = .$NumberPart))
      )
    })
  
  
  
  boundary_regression <- ggplot(summary_boundaries, aes(x = NumberPart, y = boundary_lm, colour = Strategy, fill = Strategy, group = Strategy)) +
    
    # Regression line
    geom_line(linewidth = 1.5, alpha = 0.8) +
    
    # Reference lines
    geom_hline(yintercept = c(-0.5, 0.5), linetype = "dashed", colour = "grey50") +
    
    labs(
      title = "Bayesian Cluster Group Power Analysis (Boundary Regression)",
      x = "Number of Participants",
      y = "Effect",
      colour = "Strategy",
      fill = "Strategy"
    ) +
    
    coord_cartesian(ylim = c(-1, 1)) +
    theme_minimal() +
    theme(legend.position = "right") +
    facet_wrap(~ MH_Outcome)

  
  
  line_plot     + coord_cartesian(xlim = c(0,750)) + geom_vline(xintercept = 300, linetype = "dashed", color = "red") +  geom_vline(xintercept = 80, linetype = "dashed", color = "black")
  regression_1  + coord_cartesian(xlim = c(0,1000)) + geom_vline(xintercept = 300, linetype = "dashed", color = "red") +  geom_vline(xintercept = 80, linetype = "dashed", color = "black")
  regression_2  + coord_cartesian(xlim = c(00,1000)) + geom_vline(xintercept = 300, linetype = "dashed", color = "red") +  geom_vline(xintercept = 80, linetype = "dashed", color = "black") 
  ggplotly(boundary_line  + coord_cartesian(xlim = c(10,1000)) + 
             geom_vline(xintercept = 80, linetype = "dashed", color = "black") + 
             geom_vline(xintercept = 300, linetype = "dashed", color = "red") +  
             geom_vline(xintercept = 500, linetype = "dashed", color = "orange")
           )
  boundary_regression  + coord_cartesian(xlim = c(0,1000)) + geom_vline(xintercept = 300, linetype = "dashed", color = "red") +  geom_vline(xintercept = 80, linetype = "dashed", color = "black")
  
  
  