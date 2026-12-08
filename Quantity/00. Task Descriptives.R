library(tidyverse)

setwd("U:/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Results")
#runjags.options(jagspath = "U:\\Documents\\JAGS-4.3.1\\x64\\bin\\jags-terminal.exe")

df_summary <- read.csv("U:/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/total_summary_data.csv")

df_quantity <- df_summary %>% filter(reward == "high" | reward == "low")

df_volatility <- df_summary %>% filter(reward == "volatile" | reward == "stable")


# Calculate Ratio of total time taken foraging

total_summary <- summarise(df_summary %>% group_by(participantId),
                           n_forage = sum(decision == "Forage"),
                           n_rest = sum(decision == "Rest"),
                           ratio_forage = sum(decision=="Forage")/n(),
                           moves_foraging = mean(totalMoves[decision == "Forage"]),
                           end_energy = endEnergy[presentTrial == 18]) # %>%
# bind_cols(minutes_completion = time_taken <- c(32.91666667,
#                                               66.25,
#                                               40.36666667,
#                                               34.43333333,
#                                               29.6,
#                                               51.55,
#                                               120.4,
#                                               49.28333333,
#                                               93.85,
#                                               90.96666667,
#                                               83.52,
#                                               104.19,
#                                               55.46,
#                                               24.01,
#                                               20.33))

# Calculate Forage Ratio per Participant per Reward

# Quantity
summarise(df_quantity %>% group_by(reward), # Total resting
          n_forage = sum(decision == "Forage"),
          n_rest = sum(decision == "Rest"),
          ratio_forage = sum(decision=="Forage")/n())

quantity_reward <- summarise(df_quantity %>% group_by(participantId,reward),   # Resting by Reward Quantity
                             n_forage = sum(decision == "Forage"),
                             n_rest = sum(decision == "Rest"),
                             ratio_forage = sum(decision=="Forage")/n())

odds_foraging_quant <- quantity_reward %>% # Odds of foraging by reward quantity
  group_by(participantId) %>% 
  summarise(odds_foraging_reward = ratio_forage[reward == "high"]/ratio_forage[reward == "low"])

odds_foraging_quant %>% 
  summarise(mean_odds = mean(odds_foraging_reward, na.rm = TRUE)) # < mean ODDS

# Volatility
summarise(df_volatility %>% group_by(reward), # Total resting
          n_forage = sum(decision == "Forage"),
          n_rest = sum(decision == "Rest"),
          ratio_forage = sum(decision=="Forage")/n())

volatility_reward <- summarise(df_volatility %>% group_by(participantId,reward), # Resting by Reward Volatility
                               n_forage = sum(decision == "Forage"),
                               n_rest = sum(decision == "Rest"),
                               ratio_forage = sum(decision=="Forage")/n())

odds_foraging_vol <- volatility_reward %>% # Odds of resting by Reward Volatility
  group_by(participantId) %>% 
  summarise(odds_foraging_reward = ratio_forage[reward == "volatile"]/ratio_forage[reward == "stable"])

odds_foraging_vol %>% 
  summarise(mean_odds = mean(odds_foraging_vol, na.rm = TRUE)) # < mean ODDS

# Figures + Summaries

print(total_summary)

# print(summarise(total_summary, median(minutes_completion), mean(minutes_completion)))

print(odds_foraging_quant %>% summarise(mean_odds = mean(odds_foraging_reward)))

print(odds_foraging_vol %>% summarise(mean_odds = mean(odds_foraging_reward)))



# ggplot(total_summary) + geom_density(aes(x = minutes_completion), fill = "royalblue1", alpha = 0.5) + labs(y = "Density", x = "Minutes Taken to Complete") + theme_minimal()

ggplot(total_summary) + geom_density(aes(x = end_energy), fill = "goldenrod2", alpha = 0.5) + labs(y = "Density", x = "Energy Points at End") + theme_minimal()

ggplot(total_summary) + geom_density(aes(x = ratio_forage), fill = "green3", alpha = 0.5) + labs(y = "Density", x = "Porportion of Trials Spent Foraging")  + theme_minimal()

ggplot(total_summary) + geom_density(aes(x = moves_foraging), fill = "palegreen3", alpha = 0.5) + labs(y = "Density", x = "Moves once choosing to forage") + theme_minimal()

ggplot(df_quantity, aes(x = reward, fill = fct_rev(decision))) +
  geom_bar(position = "fill", alpha = 0.7) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1", name = "Decision") + # Legend title
  scale_x_discrete(labels = c("high" = "High", "low" = "Low")) + 
  labs(y = "Proportion of Trials", x = "Reward") 

ggplot(df_volatility, aes(x = reward, fill = fct_rev(decision))) +
  geom_bar(position = "fill", alpha = 0.7) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1", name = "Decision") + # Legend title
  scale_x_discrete(labels = c("volatile" = "Volatile", "stable" = "Stable")) + 
  labs(y = "Proportion of Trials", x = "Reward") 



ggplot(df_summary) + geom_density(aes(x = energyChange, fill = rule), alpha = 0.5) + facet_wrap(~reward) # Alter proportions of rewards in stable environment?

ggplot(df_summary %>% filter(decision == "Forage")) + geom_density(aes(x = energyChange, fill = rule), alpha = 0.5) + facet_wrap(~reward) # Alter proportions of rewards in stable environment?

table(df_summary["reward"])/9
