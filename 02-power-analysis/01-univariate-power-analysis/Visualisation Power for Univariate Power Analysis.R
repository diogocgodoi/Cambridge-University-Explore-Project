

setwd("U:/Desktop/01. Projects/Foraging Task/03. Analysis/Power Analysis/univariate power analysis")
library(ggplot2)
library(dplyr)
library(plotly)
summary_iterations <- read.csv("summary_univariate.csv")



summary_iterations$MH_Outcome <- rep(0, nrow(summary_iterations))

summary_iterations <- summary_iterations[grepl("zbeta", summary_iterations$effect), ]

for (i in 1:nrow(summary_iterations)) {
  effect_name <- summary_iterations$effect[i]
  
  # Assign MH_Outcome based on variable index
  if (grepl("1", effect_name)) {
    summary_iterations$MH_Outcome[i] <- "BAI"
  } else if (grepl("2", effect_name)) {
    summary_iterations$MH_Outcome[i] <- "Reflect"
  } else {
    summary_iterations$MH_Outcome[i] <- NA
  }
  
}

summary_iterations <- summary_iterations[!is.na(summary_iterations$MH_Outcome), ]

summary_iterations <- dplyr::select(summary_iterations, -effect)

head(summary_iterations)




### Create Line Plot

line_plot <- ggplot(
  summary_iterations,
  aes(
    x = NumberPart,
    y = mean,
    colour = MH_Outcome,
    fill = MH_Outcome,
    group = MH_Outcome
  )
) +
  
  # Ribbon for HDI
  geom_ribbon(aes(ymin = HDI_low, ymax = HDI_high),
              alpha = 0.2,
              colour = NA) +
  
  # Mean line
  geom_line(aes(y = mean), linewidth = 1, alpha = 0.8) +
  
  # # Horizontal reference lines
  # geom_hline(
  #   yintercept = c(-0.5,0.5),
  #   linetype = "dashed",
  #   colour = "grey50"
  # ) +
  geom_hline(
    yintercept = c(0),
    colour = "grey50"
  ) +
  
  # Labels
  labs(
    title = "Beta Effect Sizes with 95% CI",
    x = "Number of Participants",
    y = "Beta Effect",
    colour = "MH_Outcome",
    fill = "MH_Outcome"
  ) +
  
  # Y-limits
  coord_cartesian(ylim = c(-1, 1)) +
  
  # Minimal theme
  theme_minimal() +
  theme(legend.position = "right")




### Create Linear Regression Plot 1



# Compute lm line per Strategy + MH_Outcome
summary_lines_1 <- summary_iterations %>%
  group_by(MH_Outcome) %>%
  do({
    model <- lm(mean ~ NumberPart, data = .)
    data.frame(
      NumberPart = .$NumberPart,
      mean_lm = predict(model, newdata = data.frame(NumberPart = .$NumberPart)),
      HDI_low = .$HDI_low,
      HDI_high = .$HDI_high
    )
  })

regression_1 <- ggplot(
  summary_lines_1,
  aes(
    x = NumberPart,
    y = mean_lm,
    colour = MH_Outcome,
    fill = MH_Outcome,
    group = MH_Outcome
  )
) +
  
  # HDI ribbon
  geom_ribbon(aes(ymin = HDI_low, ymax = HDI_high),
              alpha = 0.3,
              colour = NA) +
  
  # Regression line (lm)
  geom_line(linewidth = 1.5, alpha = 0.8) +
  
  # Reference lines
  geom_hline(
    yintercept = c(-0.5, 0.5),
    linetype = "dashed",
    colour = "grey50"
  ) +
  
  labs(
    title = "Bayesian Univariate Cluster Power Analysis (Regression)",
    x = "Number of Participants",
    y = "Effect",
    colour = "MH_Outcome",
    fill = "MH_Outcome"
  ) +
  
  coord_cartesian(ylim = c(-1, 01)) +
  theme_minimal() +
  theme(legend.position = "right")



### Create Linear Regression Plot 2



summary_lines <- summary_iterations %>%
  group_by(MH_Outcome) %>%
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
      HDI_high_lm = predict(lm_high, newdata = df)
    )
  })



# Plot
regression_2 <- ggplot(
  summary_lines,
  aes(
    x = NumberPart,
    y = mean_lm,
    colour = MH_Outcome,
    fill = MH_Outcome,
    group = MH_Outcome
  )
) +
  
  # Regression ribbon using predicted HDI
  geom_ribbon(aes(ymin = HDI_low_lm, ymax = HDI_high_lm),
              alpha = 0.3,
              colour = NA) +
  
  # Regression line
  geom_line(linewidth = 1.5, alpha = 0.8) +
  
  # Reference lines
  geom_hline(
    yintercept = c(-0.5, 0.5),
    linetype = "dashed",
    colour = "grey50"
  ) +
  
  labs(
    title = "Bayesian Univariate Cluster Power Analysis (Regression All)",
    x = "Number of Participants",
    y = "Effect",
    colour = "MH_Outcome",
    fill = "MH_Outcome"
  ) +
  
  coord_cartesian(ylim = c(-1, 1)) +
  theme_minimal() +
  theme(legend.position = "right")



### Boundary Calculations


summary_iterations$Boundary <- rep(0, nrow(summary_iterations))

for (i in 1:nrow(summary_iterations)) {
  effect_name <- summary_iterations$effect[i]
  
  # Assign Strategy based on cluster
  if (summary_iterations$mean[i] < 0) {
    summary_iterations$Boundary[i] <- summary_iterations$HDI_high[i]
  } else if (summary_iterations$mean[i] > 0) {
    summary_iterations$Boundary[i] <- summary_iterations$HDI_low[i]
  }
}


### Boundary Line

boundary_line <- ggplot(
  summary_iterations,
  aes(
    x = NumberPart,
    y = Boundary,
    colour = MH_Outcome,
    fill = MH_Outcome,
    group = MH_Outcome
  )
) +
  
  # Mean line
  geom_line(aes(y = mean), linewidth = 1, alpha = 0.8) +
  
  # Horizontal reference lines
  geom_hline(
    yintercept = c(-0.5, 0.5),
    linetype = "dashed",
    colour = "grey50"
  ) +
  
  # Labels
  labs(
    title = "Bayesian Univariate Cluster Power Analysis (Boundary Line)",
    x = "Number of Participants",
    y = "Boundary of effect",
    colour = "MH_Outcome",
    fill = "MH_Outcome"
  ) +
  
  # Y-limits
  coord_cartesian(ylim = c(-1, 1)) +
  
  # Minimal theme
  theme_minimal() +
  theme(legend.position = "right")


### Boundary Regression


summary_boundaries <- summary_iterations %>%
  group_by(MH_Outcome) %>%
  do({
    model <- lm(Boundary ~ NumberPart, data = .)
    data.frame(
      NumberPart = .$NumberPart,
      boundary_lm = predict(model, newdata = data.frame(NumberPart = .$NumberPart))
    )
  })



boundary_regression <- ggplot(
  summary_boundaries,
  aes(
    x = NumberPart,
    y = boundary_lm,
    colour = MH_Outcome,
    fill = MH_Outcome,
    group = MH_Outcome
  )
) +
  
  # Regression line
  geom_line(linewidth = 1.5, alpha = 0.8) +
  
  # Reference lines
  geom_hline(
    yintercept = c(-0.5, 0.5),
    linetype = "dashed",
    colour = "grey50"
  ) +
  
  labs(
    title = "Bayesian Univariate Cluster Power Analysis (Boundary Regression)",
    x = "Number of Participants",
    y = "Effect",
    colour = "MH_Outcome",
    fill = "MH_Outcome"
  ) +
  
  coord_cartesian(ylim = c(-1, 1)) +
  theme_minimal() +
  theme(legend.position = "right")



line_plot     + coord_cartesian(xlim = c(0, 700)) + geom_vline(xintercept = 300,
                                                                linetype = "dashed",
                                                                color = "red") +  geom_vline(xintercept = 80,
                                                                                             linetype = "dashed",
                                                                                             color = "black")
regression_1  + coord_cartesian(xlim = c(0, 1000)) + geom_vline(xintercept = 300,
                                                                linetype = "dashed",
                                                                color = "red") +  geom_vline(xintercept = 80,
                                                                                             linetype = "dashed",
                                                                                             color = "black")
regression_2  + coord_cartesian(xlim = c(000, 1000)) + geom_vline(xintercept = 300,
                                                                  linetype = "dashed",
                                                                  color = "red") +  geom_vline(xintercept = 80,
                                                                                               linetype = "dashed",
                                                                                               color = "black")
  boundary_line  + coord_cartesian(xlim = c(10, 500)) +
    geom_vline(
      xintercept = 80,
      linetype = "dashed",
      color = "black"
    ) +
    geom_vline(
      xintercept = 300,
      linetype = "dashed",
      color = "red"
    # ) +
    # geom_vline(
    #   xintercept = 500,
    #   linetype = "dashed",
    #   color = "orange"
    )

boundary_regression  + coord_cartesian(xlim = c(0, 1000)) + geom_vline(xintercept = 300,
                                                                       linetype = "dashed",
                                                                       color = "red") +  geom_vline(xintercept = 80,
                                                                                                    linetype = "dashed",
                                                                                                    color = "black")


