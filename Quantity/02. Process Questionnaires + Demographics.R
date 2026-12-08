library(dplyr)
library(runjags)
library(coda)
library(purrr)

wd <- "U:/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/Output"

setwd(wd) 

demographics_raw <- read.csv("total_demographics.csv")

questionnaires_raw <- read.csv("total_questionnaires.csv")

demographics_clean <- data.frame( # Clean demographics and put everything in numerical format for foraging_data.csv
  participant_id = demographics_raw$participant_id,
  age = demographics_raw$age,
  gender = ifelse(demographics_raw$sex == "Male", 1, 0),
  education = dplyr::case_when(
    demographics_raw$education == "Did not complete GCSE" ~ 1L,
    demographics_raw$education == "GCSE level" ~ 2L,
    demographics_raw$education == "A-level" ~ 3L,
    demographics_raw$education == "College or trade school" ~ 4L,
    demographics_raw$education == "Undergraduate" ~ 5L,
    demographics_raw$education == "Postgraduate" ~ 6L,
    TRUE ~ NA_integer_
  ),
  medication = demographics_raw$medicationStatus,
  video_games = demographics_raw$videoGames,
  diagnosis = demographics_raw$MH1,
  previous_medication = demographics_raw$MH2,
  talk_therapy = demographics_raw$MH3,
  ever_mood = demographics_raw$MH4
)


questionnaires_clean <- questionnaires_raw %>% # Turn everything into numerical format
  select(-c("BDI.Page_bdi9", "participant_id", "X")) %>%
  mutate(
    across(everything(), ~ case_when(
      . %in% c("1a", "1b")        ~ 1,
      . %in% c("2a", "2b")        ~ 2,
      . %in% c("3a", "3b")        ~ 3,
      TRUE                              ~ as.numeric(.)
    ))
  )

quest_names <- names(questionnaires_clean)


### Constructing Raw Questionnaire Data Frame

depression_rows <- rowSums(
  select(questionnaires_clean, all_of(quest_names[grepl("BDI|PHQ", quest_names)])),
  na.rm = TRUE
)

depression_measure <- ifelse(is.na(questionnaires_clean$BDI.Page_bdi1), "PHQ", "BDI")

anxiety_rows <- rowSums(
  select(questionnaires_clean, all_of(quest_names[grepl("BAI|GAD", quest_names)])),
  na.rm = TRUE)

anxiety_measure <- ifelse(is.na(questionnaires_clean$BDI.Page_bdi1), "GAD", "BAI")

SHAPS_rows <- rowSums(
  select(questionnaires_clean, all_of(quest_names[grepl("SHAPS", quest_names)])),
  na.rm = TRUE)

RRS_rows <- rowSums(
  select(questionnaires_clean, all_of(quest_names[grepl("_rrs([1-9]|10)$", quest_names)])),
  na.rm = TRUE)

reflection_rows <- rowSums(
  select(questionnaires_clean, all_of(quest_names[grepl("_rrs([6-9]|10)$", quest_names)])),
  na.rm = TRUE)

brooding_rows <- rowSums(
  select(questionnaires_clean, all_of(quest_names[grepl("_rrs[1-5]$", quest_names)])),
  na.rm = TRUE)


IUS_rows <- rowSums(
  select(questionnaires_clean, all_of(quest_names[grepl("IUS", quest_names)])),
  na.rm = TRUE)


questionnaires_sums <- data.frame( # Summarise questionnaire sums
  participant_id = questionnaires_clean$participantID,
  depression_total = depression_rows,
  depression_measure = depression_measure,
  anxiety_total = anxiety_rows,
  anxiety_measure = anxiety_measure,
  SHAPS_total = SHAPS_rows,
  RRS_total = RRS_rows,
  brooding_total = brooding_rows,
  reflection_total = reflection_rows,
  IUS_total = IUS_rows
  )

### Transform BDI and BAI into PHQ and GAD

questionnaires_sums <- questionnaires_sums %>%
  mutate(
    
    # depression score (PHQ metric)
    phq_total = if_else(
      depression_measure == "BDI",
      0.422 * depression_total + 2.308,
      depression_total
    ),
    
    # anxiety score (GAD metric)
    gad_total = if_else(
      depression_measure == "BDI",
      0.580 * anxiety_total + 0.256,
      anxiety_total
    )
  )


demographics_questionnaires <- left_join(
  demographics_clean,
  questionnaires_sums,
  by = "participant_id"
)

write.csv(demographics_questionnaires, "demographics_questionnaires.csv")
