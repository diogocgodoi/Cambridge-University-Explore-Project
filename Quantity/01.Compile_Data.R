library(dplyr)
library(runjags)
library(coda)
library(purrr)

datapath <- "U:/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Results"
#datapath <- "/home/dg04/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Results"
setwd(datapath) 

outpath <- "U:/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/Output"

df_summary <- read.csv("U:/Desktop/01. Projects/Foraging Task/03. Analysis/Final Analyses/Quantity/Output/total_summary_data.csv")

df_quantity <- df_summary %>% filter(reward == "high" | reward == "low") %>% filter(participant_id != 54430) # Extract quanitity participants

id_numbers <- sort(unique(df_quantity$participant_id))

# Find participant numbers 
file_names <- list.files(
  datapath,
  recursive = TRUE,
  full.names = TRUE
)

base_names <- basename(file_names)

demographics_list <- list()

questionnaires_list <- list()

summary_list <- list()
missing_summary <- c()

environment_list <- list()
value_list <- list()

### Fix BDI Number mismatch - Move those who responded BDI9 forward by 1.
fix_bdi_alignment <- function(df) {
  if (!"BDI.Page_bdi9" %in% names(df)) return(df)
  
  # Treat missing bdi21 column the same as NA value
  if (!"BDI.Page_bdi21" %in% names(df)) df[["BDI.Page_bdi21"]] <- NA
  
  needs_fix <- !is.na(df[["BDI.Page_bdi9"]]) & is.na(df[["BDI.Page_bdi21"]])
  
  if (any(needs_fix)) {
    shift_cols_from <- paste0("BDI.Page_bdi", 9:20)
    shift_cols_to   <- paste0("BDI.Page_bdi", 10:21)
    
    for (col in c(shift_cols_from, shift_cols_to)) {
      if (!col %in% names(df)) df[[col]] <- NA
    }
    
    df[needs_fix, shift_cols_to] <- df[needs_fix, shift_cols_from]
    df[needs_fix, "BDI.Page_bdi9"] <- NA
  }
  
  return(df)
}

extract_meta <- function(df) {
  # Find metadata rows (contain "Trial" in the first column)
  meta_rows <- grepl("Trial", df[[1]], ignore.case = TRUE)
  
  # Parse trial and environment from each metadata row
  meta_values <- df[[1]][meta_rows]
  trial_nums <- as.numeric(gsub(".*Trial\\s*(\\d+).*", "\\1", meta_values))
  env_nums <- as.numeric(gsub(".*Environment\\s*(\\d+).*", "\\1", meta_values))
  
  # Build a lookup: for each data row, which metadata row precedes it?
  row_indices <- seq_len(nrow(df))
  meta_positions <- which(meta_rows)
  
  # Assign each row to the most recent preceding metadata row
  group <- findInterval(row_indices, meta_positions)
  
  # Add columns (group 0 means before any metadata row — shouldn't happen)
  df$trial <- ifelse(group > 0, trial_nums[group], NA)
  df$environment_id <- ifelse(group > 0, env_nums[group], NA)
  
  # Drop metadata rows
  df <- df[!meta_rows, ]
  
  return(df)
}


safe_read_demographics <- function(file, expected_cols) {
  
  lines <- readLines(file, warn = FALSE)
  
  header <- lines[1]
  data_lines <- lines[-1]
  
  fixed_rows <- list()
  buffer <- ""
  
  for (line in data_lines) {
    
    # accumulate lines
    if (buffer == "") {
      buffer <- line
    } else {
      buffer <- paste(buffer, line, sep = " ")
    }
    
    parts <- strsplit(buffer, ",")[[1]]
    
    # row complete
    if (length(parts) >= length(expected_cols)) {
      
      # merge exploded medication columns
      if (length(parts) > length(expected_cols)) {
        
        med_col <- which(expected_cols == "medicationsList")
        n_extra <- length(parts) - length(expected_cols)
        med_end <- med_col + n_extra
        
        medication <- paste(parts[med_col:med_end], collapse = " ")
        
        parts <- c(
          parts[1:(med_col-1)],
          medication,
          parts[(med_end+1):length(parts)]
        )
      }
      
      fixed_rows[[length(fixed_rows)+1]] <-
        paste(parts, collapse = ",")
      
      buffer <- ""
    }
  }
  
  fixed_text <- paste(
    c(header, unlist(fixed_rows)),
    collapse = "\n"
  )
  
  read.csv(
    text = fixed_text,
    colClasses = "character",
    check.names = FALSE
  )
}
  
for (id in id_numbers) { # Extract for every one
  

  #### Demographics_File
  
  expected_cols <- c("participantID", "age", "sex", "education", "medicationStatus", 
                     "medicationsList", "videoGames", "MH1", "MH2", "MH3", "MH4", "timestamp")
  
  demographics_file <- file_names[
    grep(
      paste0("^", id, "_demographics_data\\.csv$"),
      base_names
    )
  ]
  
  if (length(demographics_file) > 0) {
    
    temp_df <- tryCatch(
      safe_read_demographics(demographics_file[1], expected_cols),
      error = function(e) NULL
    )
    
  } else {
    temp_df <- NULL
  }
  
  if (!is.null(temp_df)) {
    temp_df <- temp_df[, !colnames(temp_df) %in% c("X", "participantID")]
    rownames(temp_df) <- NULL
    temp_df$participant_id <- id
    demographics_list[[as.character(id)]] <- temp_df
  }
  
  #### Questionnaires_file
  
  questionnaires_file <- file_names[
    grep(
      paste0("^", id, "_questionnaires\\.csv$"),
      base_names
    )
  ]
  
  temp_df <- tryCatch(
    read.csv(questionnaires_file[1], colClasses = "character"),
    error = function(e) NULL
  )
  
  
  if (!is.null(temp_df)) {
    temp_df <- fix_bdi_alignment(temp_df)
    temp_df$participant_id <- id
    questionnaires_list[[as.character(id)]] <- temp_df
  }
  
  
  
  ### Summary_File
  
  summary_file <- file_names[
    grep(paste0(id, "_summary_data\\.csv$"), base_names)
  ]
  
  
  if (length(summary_file) == 0) {
    missing_summary <- c(missing_summary,  "Summary", id)
    next
  }
  
  temp_df <- tryCatch(
    read.csv(summary_file[1]),
    error = function(e) NULL
  )
  
  if (!is.null(temp_df)) {
    temp_df$participant_id <- id
    summary_list[[as.character(id)]] <- temp_df
  }
  
  ### Environment Data
  
  environment_files <- file_names[
    grep(paste0(id, "_env_block[0-9]+\\.csv$"), base_names)
  ]
  
  
  temp_df <- environment_files |>
    map(~ tryCatch(
      read.csv(.x, colClasses = "character") |> extract_meta(),
      error = function(e) { message("Error reading ", .x, ": ", e$message); NULL }
    )) |>
    compact() |>
    bind_rows() |>
    type.convert(as.is = TRUE)
   

  temp_df$participant_id <- id
  temp_df <- temp_df |>
    mutate(block = ceiling(trial / 3))
  environment_list[[as.character(id)]] <- temp_df
  
  ### value Data
  
  value_files <- file_names[
    grep(paste0(id, "_block_[0-9]+\\.csv$"), base_names)
  ]
  

  temp_df <- value_files |>
    map(~ tryCatch(
      read.csv(.x, colClasses = "character") |> extract_meta(),
      error = function(e) { message("Error reading ", .x, ": ", e$message); NULL }
    )) |>
    compact() |>
    bind_rows() 
  
  
  temp_df$participant_id <- id
  temp_df <- temp_df |>
    mutate(block = ceiling(trial / 3))
  value_list[[as.character(id)]] <- temp_df
  
  
  
}


if (length(missing_summary) > 0) {
  message("Missing summary files for: ", paste(missing_summary, collapse = ", "))
}

### 

demographics_data <- bind_rows(
  lapply(demographics_list, function(x) {
    rownames(x) <- NULL
    x
  })
)

df <- demographics_data

df <- df %>%
  filter(!is.na(participant_id))

total_demographics_data <- df %>%
  group_by(participant_id) %>%
  summarise(
    across(
      everything(),
      ~ paste(unique(na.omit(.)), collapse = " ")
    ),
    .groups = "drop"
  )



total_questionnaires_data <- questionnaires_list |>
  lapply(\(x) { rownames(x) <- NULL; x }) |>
  bind_rows()


###

total_summary_data <- bind_rows(summary_list)

total_environment_data <- bind_rows(environment_list)

total_value_data<- bind_rows(value_list)

setwd(outpath)

write.csv(total_demographics_data, "total_demographics.csv")

write.csv(total_questionnaires_data, "total_questionnaires.csv")

write.csv(total_summary_data, "total_summary_data.csv")

write.csv(total_environment_data, "total_visit_data.csv")

write.csv(total_value_data, "total_value_data.csv")


print("Data Compilation = DONE!")
