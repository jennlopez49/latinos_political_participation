# =============================================================================
# BISG RACE PREDICTION - COMPLETE SCRIPT
# Run from terminal: caffeinate -i Rscript bisg_script.R
# =============================================================================

# Libraries
library(tidyverse)
library(data.table)
library(wru)

# Config
config <- list(
  base_path = "/Volumes/easystore",
  fl_path = "/Volumes/TOSHIBA EXT/FL_VoterFiles",
  clean_folder_name = "cleaned_data"
)

# Log file
log_file <- "/Volumes/TOSHIBA EXT/NY_VoterFiles/bisg_processing_log.txt"

log_msg <- function(msg) {
  timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  full_msg <- paste(timestamp, "-", msg)
  cat(full_msg, "\n")
  write(full_msg, log_file, append = TRUE)
}

# =============================================================================
# STEP 4A: VALIDATE BISG ON FLORIDA DATA
# =============================================================================

validate_bisg_florida <- function(sample_size = 100000) {
  cat("\n", strrep("=", 70), "\n")
  cat("VALIDATING BISG PREDICTIONS ON FLORIDA DATA\n")
  cat(strrep("=", 70), "\n\n")
  
  fl_folder <- file.path(config$fl_path)
  
  validation_files <- list.files(
    fl_folder,
    pattern = "\\d{4}\\.\\d{2}\\.\\d{2}_registration_clean\\.csv$",
    full.names = TRUE,
    recursive = TRUE
  )
  
  if (length(validation_files) == 0) {
    stop("No FL cleaned files found for validation")
  }
  
  validation_file <- validation_files[which.max(file.info(validation_files)$mtime)]
  cat("Using validation file:", basename(validation_file), "\n")
  cat("Reading sample of", format(sample_size, big.mark = ","), "records...\n")
  
  fl_raw <- fread(validation_file,
                  select = c("NameLast", "Race", "ResidenceZipcode", "CountyCode"))
  fl_data <- fl_raw[sample(nrow(fl_raw), min(sample_size, nrow(fl_raw))), ]
  rm(fl_raw)
  
  fl_county_fips <- tibble(
    CountyCode = c(
      "ALA","BAK","BAY","BRA","BRE","BRO","CAL","CHA","CIT","CLA",
      "CLL","CLM","DAD","DES","DIX","DUV","ESC","FLA","FRA","GAD",
      "GIL","GLA","GUL","HAM","HAR","HEN","HER","HIG","HIL","HOL",
      "IND","JAC","JEF","LAF","LAK","LEE","LEO","LEV","LIB","MAD",
      "MAN","MON","MRN","MRT","NAS","OKA","OKE","ORA","OSC","PAL",
      "PAS","PIN","POL","PUT","SAN","SAR","SEM","STJ","STL","SUM",
      "SUW","TAY","UNI","VOL","WAK","WAL","WAS"
    ),
    county_fips = c(
      "001","003","005","007","009","011","013","015","017","019",
      "021","023","086","027","029","031","033","035","037","039",
      "041","043","045","047","049","051","053","055","057","059",
      "061","063","065","067","069","071","073","075","077","079",
      "081","087","083","085","089","091","093","095","097","099",
      "101","103","105","107","113","115","113","109","111","119",
      "121","123","125","127","129","131","133"
    )
  )
  
  fl_prepared <- fl_data %>%
    filter(!is.na(NameLast), !is.na(CountyCode)) %>%
    mutate(surname = toupper(NameLast),
           state = "FL") %>%
    left_join(fl_county_fips, by = "CountyCode") %>%
    mutate(county = county_fips) %>%
    select(surname, county, state, Race)
  
  cat("Valid records for BISG:", format(nrow(fl_prepared), big.mark = ","), "\n\n")
  cat("Running BISG predictions...\n")
  
  fl_predicted <- predict_race(
    voter.file = fl_prepared,
    surname.only = FALSE,
    census.geo = "county",
    census.key = NULL
  )
  
  fl_predicted <- fl_predicted %>%
    mutate(
      pred_race = case_when(
        pred.his >= 0.5 ~ "Hispanic",
        pred.whi >= 0.5 ~ "White",
        pred.bla >= 0.5 ~ "Black",
        pred.asi >= 0.5 ~ "Asian",
        pred.oth >= 0.5 ~ "Other",
        TRUE ~ "Mixed/Uncertain"
      ),
      pred_prob = pmax(pred.his, pred.whi, pred.bla, pred.asi, pred.oth, na.rm = TRUE)
    )
  
  fl_predicted <- fl_predicted %>%
    mutate(
      actual_race_std = case_when(
        Race == 1 ~ "American Indian",
        Race == 2 ~ "Asian",
        Race == 3 ~ "Black",
        Race == 4 ~ "Hispanic",
        Race == 5 ~ "White",
        Race == 6 ~ "Other",
        Race == 7 ~ "Multi-racial",
        Race == 9 ~ "Unknown",
        TRUE ~ as.character(Race)
      )
    )
  
  cat("\n", strrep("-", 70), "\n")
  cat("VALIDATION RESULTS\n")
  cat(strrep("-", 70), "\n\n")
  
  overall_accuracy <- mean(fl_predicted$pred_race == fl_predicted$actual_race_std, na.rm = TRUE)
  cat("Overall Accuracy:", round(100 * overall_accuracy, 2), "%\n\n")
  
  cat("Accuracy by Race Category:\n")
  accuracy_by_race <- fl_predicted %>%
    group_by(actual_race_std) %>%
    summarise(
      Count = n(),
      Correct = sum(pred_race == actual_race_std, na.rm = TRUE),
      Accuracy = round(100 * Correct / Count, 2),
      .groups = "drop"
    ) %>%
    arrange(desc(Count))
  
  print(accuracy_by_race)
  
  cat("\n", strrep("-", 70), "\n")
  cat("HISPANIC PREDICTION PERFORMANCE\n")
  cat(strrep("-", 70), "\n\n")
  
  hispanic_actual <- fl_predicted$actual_race_std == "Hispanic"
  hispanic_pred <- fl_predicted$pred_race == "Hispanic"
  
  true_positive <- sum(hispanic_actual & hispanic_pred, na.rm = TRUE)
  false_positive <- sum(!hispanic_actual & hispanic_pred, na.rm = TRUE)
  true_negative <- sum(!hispanic_actual & !hispanic_pred, na.rm = TRUE)
  false_negative <- sum(hispanic_actual & !hispanic_pred, na.rm = TRUE)
  
  sensitivity <- true_positive / (true_positive + false_negative)
  precision <- true_positive / (true_positive + false_positive)
  f1_score <- 2 * (precision * sensitivity) / (precision + sensitivity)
  
  cat("Sensitivity (Recall):", round(100 * sensitivity, 2), "%\n")
  cat("Precision:", round(100 * precision, 2), "%\n")
  cat("F1 Score:", round(f1_score, 3), "\n\n")
  
  confusion <- table(
    Actual = ifelse(hispanic_actual, "Hispanic", "Non-Hispanic"),
    Predicted = ifelse(hispanic_pred, "Hispanic", "Non-Hispanic")
  )
  print(confusion)
  
  output_dir <- file.path(config$fl_path, "bisg_validation")
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  write_csv(fl_predicted, file.path(output_dir, "bisg_validation_results.csv"))
  write_csv(accuracy_by_race, file.path(output_dir, "accuracy_by_race.csv"))
  
  cat("\nValidation results saved to:", output_dir, "\n")
  
  return(list(
    data = fl_predicted,
    accuracy = accuracy_by_race,
    hispanic_metrics = list(
      sensitivity = sensitivity,
      precision = precision,
      f1_score = f1_score
    )
  ))
}

# =============================================================================
# STEP 4B: APPLY BISG TO A SINGLE NY FILE
# =============================================================================

apply_bisg_to_ny_file <- function(file_path, output_path) {
  cat("\n  Processing:", basename(file_path), "\n")
  
  ny_county_fips <- tibble(
    COUNTYCODE = c(1,2,3,4,5,6,7,8,9,10,
                   11,12,13,14,15,16,17,18,19,20,
                   21,22,23,24,25,26,27,28,29,30,
                   31,32,33,34,35,36,37,38,39,40,
                   41,42,43,44,45,46,47,48,49,50,
                   51,52,53,54,55,56,57,58,59,60,
                   61,62),
    county_name = c("Albany","Allegany","Bronx","Broome","Cattaraugus","Cayuga",
                    "Chautauqua","Chemung","Chenango","Clinton","Columbia","Cortland",
                    "Delaware","Dutchess","Erie","Essex","Franklin","Fulton","Genesee",
                    "Greene","Hamilton","Herkimer","Jefferson","Kings","Lewis",
                    "Livingston","Madison","Monroe","Montgomery","Nassau","New York",
                    "Niagara","Oneida","Onondaga","Ontario","Orange","Orleans","Oswego",
                    "Otsego","Putnam","Queens","Rensselaer","Richmond","Rockland",
                    "Saratoga","Schenectady","Schoharie","Schuyler","Seneca",
                    "St.Lawrence","Steuben","Suffolk","Sullivan","Tioga","Tompkins",
                    "Ulster","Warren","Washington","Wayne","Westchester","Wyoming","Yates"),
    county_fips = c("001","003","005","007","009","011","013","015","017","019",
                    "021","023","025","027","029","031","033","035","037","039",
                    "041","043","045","047","049","051","053","055","057","059",
                    "061","063","065","067","069","071","073","075","077","079",
                    "081","083","085","087","091","093","095","097","099","089",
                    "101","103","105","107","109","111","113","115","117","119",
                    "121","123")
  )
  
  # Read NY data
  ny_data <- fread(file_path,
                   select = c("SBOEID", "LASTNAME", "FIRSTNAME",
                              "RZIP5", "COUNTYCODE", "ENROLLMENT",
                              "DOB", "GENDER", "STATUS"))
  
  # Deduplicate
  ny_data <- ny_data %>% distinct(SBOEID, .keep_all = TRUE)
  
  cat("    Records:", format(nrow(ny_data), big.mark = ","), "\n")
  
  # Prepare for BISG
  ny_prepared <- ny_data %>%
    filter(!is.na(LASTNAME), !is.na(COUNTYCODE)) %>%
    mutate(
      surname = toupper(LASTNAME),
      county = ny_county_fips$county_fips[match(COUNTYCODE, ny_county_fips$COUNTYCODE)],
      state = "NY"
    ) %>%
    filter(!is.na(county))
  
  unmatched <- sum(is.na(ny_county_fips$county_fips[match(ny_data$COUNTYCODE, ny_county_fips$COUNTYCODE)]))
  if (unmatched > 0) {
    cat("    WARNING:", unmatched, "records had unmapped county codes\n")
  }
  
  cat("    Valid for BISG:", format(nrow(ny_prepared), big.mark = ","), "\n")
  
  # Run BISG in batches
  batch_size <- 50000
  n_batches <- ceiling(nrow(ny_prepared) / batch_size)
  cat("    Processing in", n_batches, "batches...\n")
  
  all_predictions <- list()
  
  for (i in 1:n_batches) {
    start_idx <- (i - 1) * batch_size + 1
    end_idx <- min(i * batch_size, nrow(ny_prepared))
    batch <- ny_prepared[start_idx:end_idx, ]
    
    batch_pred <- predict_race(
      voter.file = batch %>% select(surname, county, state),
      surname.only = FALSE,
      #surname.year = 2020,
      census.geo = "county",
      census.key = NULL
    )
    
    all_predictions[[i]] <- batch_pred
    
    if (i %% 10 == 0) {
      cat("      Batch", i, "of", n_batches, "\n")
    }
  }
  
  ny_predicted <- bind_rows(all_predictions)
  
  ny_predicted <- ny_predicted %>%
    mutate(
      pred_race = case_when(
        pred.his >= 0.5 ~ "Hispanic",
        pred.whi >= 0.5 ~ "White",
        pred.bla >= 0.5 ~ "Black",
        pred.asi >= 0.5 ~ "Asian",
        pred.oth >= 0.5 ~ "Other",
        TRUE ~ "Mixed/Uncertain"
      ),
      pred_prob = pmax(pred.his, pred.whi, pred.bla, pred.asi, pred.oth, na.rm = TRUE),
      likely_hispanic = pred.his >= 0.5,
      very_likely_hispanic = pred.his >= 0.7
    )
  
  # Join back to original data
  ny_with_race <- bind_cols(
    ny_prepared %>% select(SBOEID),
    ny_predicted %>% select(pred_race, pred.his, pred.whi, pred.bla,
                            pred.asi, pred.oth, pred_prob, likely_hispanic,
                            very_likely_hispanic)
  ) %>%
    distinct(SBOEID, .keep_all = TRUE) %>%
    right_join(ny_data, by = "SBOEID")
  
  # Save
  dir.create(dirname(output_path), showWarnings = FALSE, recursive = TRUE)
  fwrite(ny_with_race, output_path)
  
  if (file.exists(output_path)) {
    cat("    [SAVED]", basename(output_path), "\n")
  } else {
    cat("    [WARNING] File not saved:", output_path, "\n")
  }
  
  hispanic_count <- sum(ny_with_race$likely_hispanic, na.rm = TRUE)
  hispanic_pct <- round(100 * hispanic_count / nrow(ny_with_race), 2)
  cat("    Hispanic predictions:", format(hispanic_count, big.mark = ","),
      "(", hispanic_pct, "%)\n")
  
  return(hispanic_count)
}

# =============================================================================
# STEP 4C: APPLY BISG TO ALL NY FILES
# =============================================================================

apply_bisg_to_all_ny <- function() {
  log_msg("Starting BISG processing for all NY files")
  
  cat("\n", strrep("=", 70), "\n")
  cat("APPLYING BISG TO ALL NY FILES\n")
  cat(strrep("=", 70), "\n\n")
  
  ny_base <- file.path(config$base_path, "NY_VoterFiles")
  toshiba_base <- "/Volumes/TOSHIBA EXT/NY_VoterFiles"
  
  year_folders <- list.dirs(ny_base, recursive = FALSE) %>%
    .[grepl("NY_VoterFiles_\\d{4}$", basename(.))]
  
  log_msg(paste("Found", length(year_folders), "year folders"))
  
  summary <- list()
  
  for (year_folder in year_folders) {
    year <- str_extract(basename(year_folder), "\\d{4}$")
    
    cat("\nYear:", year, "\n")
    cat(strrep("-", 50), "\n")
    log_msg(paste("Processing year:", year))
    
    cleaned_folder <- file.path(year_folder, config$clean_folder_name)
    if (!dir.exists(cleaned_folder)) {
      log_msg(paste("No cleaned folder found for year:", year))
      next
    }
    
    
### ##### Making Table for CH. 4 Summary Stats for NY ==========================
    # Generate summary table across all years
    generate_bisg_summary <- function() {
      toshiba_base <- "/Volumes/TOSHIBA EXT/NY_VoterFiles"
      
      ny_county_fips <- tibble(
        COUNTYCODE = c(1,2,3,4,5,6,7,8,9,10,
                       11,12,13,14,15,16,17,18,19,20,
                       21,22,23,24,25,26,27,28,29,30,
                       31,32,33,34,35,36,37,38,39,40,
                       41,42,43,44,45,46,47,48,49,50,
                       51,52,53,54,55,56,57,58,59,60,
                       61,62),
        county_name = c("Albany","Allegany","Bronx","Broome","Cattaraugus","Cayuga",
                        "Chautauqua","Chemung","Chenango","Clinton","Columbia","Cortland",
                        "Delaware","Dutchess","Erie","Essex","Franklin","Fulton","Genesee",
                        "Greene","Hamilton","Herkimer","Jefferson","Kings","Lewis",
                        "Livingston","Madison","Monroe","Montgomery","Nassau","New York",
                        "Niagara","Oneida","Onondaga","Ontario","Orange","Orleans","Oswego",
                        "Otsego","Putnam","Queens","Rensselaer","Richmond","Rockland",
                        "Saratoga","Schenectady","Schoharie","Schuyler","Seneca",
                        "St.Lawrence","Steuben","Suffolk","Sullivan","Tioga","Tompkins",
                        "Ulster","Warren","Washington","Wayne","Westchester","Wyoming","Yates"),
        county_fips = c("001","003","005","007","009","011","013","015","017","019",
                        "021","023","025","027","029","031","033","035","037","039",
                        "041","043","045","047","049","051","053","055","057","059",
                        "061","063","065","067","069","071","073","075","077","079",
                        "081","083","085","087","091","093","095","097","099","089",
                        "101","103","105","107","109","111","113","115","117","119",
                        "121","123")
      )
      
      spot_check_counties <- c("Bronx", "Queens", "New York", "Kings", "Westchester")
      
      year_folders <- list.dirs(toshiba_base, recursive = FALSE) %>%
        .[grepl("NY_VoterFiles_\\d{4}$", basename(.))]
      
      summary_rows <- list()
      
      for (year_folder in sort(year_folders)) {
        year <- str_extract(basename(year_folder), "\\d{4}$")
        bisg_folder <- file.path(year_folder, "bisg_enhanced")
        
        if (!dir.exists(bisg_folder)) next
        
        bisg_files <- list.files(bisg_folder, pattern = "_bisg\\.csv$", full.names = TRUE)
        if (length(bisg_files) == 0) next
        
        # Use most recent file for the year
        latest_file <- bisg_files[which.max(file.info(bisg_files)$mtime)]
        cat("Year", year, "- using:", basename(latest_file), "\n")
        
        df <- fread(latest_file, select = c("SBOEID", "COUNTYCODE", "likely_hispanic"))
        
        # Join county names
        df <- df %>% left_join(ny_county_fips, by = "COUNTYCODE")
        
        # Overall stats
        total <- nrow(df)
        hispanic <- sum(df$likely_hispanic, na.rm = TRUE)
        pct_hispanic <- round(100 * hispanic / total, 1)
        
        # Spot check counties
        spot <- df %>%
          filter(county_name %in% spot_check_counties) %>%
          group_by(county_name) %>%
          summarise(pct = round(100 * mean(likely_hispanic, na.rm = TRUE), 1)) %>%
          pivot_wider(names_from = county_name, values_from = pct)
        
        summary_rows[[year]] <- tibble(
          Year = year,
          File = basename(latest_file),
          Total_Voters = total,
          Hispanic_Count = hispanic,
          Pct_Hispanic = pct_hispanic
        ) %>%
          bind_cols(spot)
      }
      
      summary_table <- bind_rows(summary_rows)
      
      cat("\n", strrep("=", 70), "\n")
      cat("BISG SUMMARY TABLE\n")
      cat(strrep("=", 70), "\n\n")
      print(summary_table)
      
      # Save
      write_csv(summary_table, 
                file.path(toshiba_base, "bisg_summary_table.csv"))
      cat("\nSaved to:", file.path(toshiba_base, "bisg_summary_table.csv"), "\n")
      
      return(summary_table)
    }
    
    # Run after all files are processed
    # summary_table <- generate_bisg_summary()
    
    cleaned_files <- list.files(cleaned_folder, pattern = "_clean\\.csv$", full.names = TRUE)
    if (length(cleaned_files) == 0) {
      log_msg(paste("No cleaned files found for year:", year))
      next
    }
    
    bisg_folder <- file.path(toshiba_base, paste0("NY_VoterFiles_", year), "bisg_enhanced")
    dir.create(bisg_folder, showWarnings = FALSE, recursive = TRUE)
    
    year_summary <- list()
    
    for (clean_file in cleaned_files) {
      filename <- basename(clean_file)
      output_file <- file.path(bisg_folder, str_replace(filename, "_clean", "_bisg"))
      
      cat("  Output path:", output_file, "\n")
      
      if (file.exists(output_file)) {
        cat("  [SKIP]", filename, "\n")
        log_msg(paste("Skipping (already processed):", filename))
        next
      }
      
      log_msg(paste("Starting:", filename))
      start_time <- Sys.time()
      
      tryCatch({
        hispanic_count <- apply_bisg_to_ny_file(clean_file, output_file)
        year_summary[[filename]] <- hispanic_count
        
        elapsed <- round(difftime(Sys.time(), start_time, units = "mins"), 1)
        log_msg(paste("Completed:", filename, "| Hispanics:", hispanic_count,
                      "| Time:", elapsed, "mins"))
      }, error = function(e) {
        log_msg(paste("ERROR processing", filename, ":", e$message))
        cat("  [ERROR]", e$message, "\n")
      })
    }
    
    summary[[year]] <- year_summary
    log_msg(paste("Year", year, "complete"))
  }
  
  log_msg("All NY files processed")
  cat("\n", strrep("=", 70), "\n")
  cat("BISG APPLICATION COMPLETE\n")
  cat(strrep("=", 70), "\n\n")
  
  return(summary)
}

# =============================================================================
# RUN
# =============================================================================

# 

# Optional: validate FL first
# validation_results <- validate_bisg_florida(sample_size = 500000)

# Run full NY batch
bisg_results <- apply_bisg_to_all_ny()

# Mac notification when done
system('osascript -e \'display notification "BISG processing complete!" with title "R" sound name "Glass"\'')

## =====================
# Inspecting specific counties from 2023 to compare to outside est 
## ======================
# Load the saved file and check Hispanic % by county
bisg_2023 <- fread("/Volumes/TOSHIBA EXT/NY_VoterFiles/NY_VoterFiles_2023/bisg_enhanced/AllNYSVoters_2023.04.10_bisg.csv")

# Hispanic % by county
bisg_2023 %>%
  left_join(ny_county_fips, by = "COUNTYCODE") %>%
  group_by(county_name) %>%
  summarise(
    total = n(),
    hispanic = sum(likely_hispanic, na.rm = TRUE),
    pct_hispanic = round(100 * hispanic / total, 1)
  ) %>%
  arrange(desc(pct_hispanic)) %>%
  print(n = 62)

######## Summary Stat Table for Ch.4 ===========================================
# Generate summary table across all years
generate_bisg_summary <- function() {
  toshiba_base <- "/Volumes/TOSHIBA EXT/NY_VoterFiles"
  
  ny_county_fips <- tibble(
    COUNTYCODE = c(1,2,3,4,5,6,7,8,9,10,
                   11,12,13,14,15,16,17,18,19,20,
                   21,22,23,24,25,26,27,28,29,30,
                   31,32,33,34,35,36,37,38,39,40,
                   41,42,43,44,45,46,47,48,49,50,
                   51,52,53,54,55,56,57,58,59,60,
                   61,62),
    county_name = c("Albany","Allegany","Bronx","Broome","Cattaraugus","Cayuga",
                    "Chautauqua","Chemung","Chenango","Clinton","Columbia","Cortland",
                    "Delaware","Dutchess","Erie","Essex","Franklin","Fulton","Genesee",
                    "Greene","Hamilton","Herkimer","Jefferson","Kings","Lewis",
                    "Livingston","Madison","Monroe","Montgomery","Nassau","New York",
                    "Niagara","Oneida","Onondaga","Ontario","Orange","Orleans","Oswego",
                    "Otsego","Putnam","Queens","Rensselaer","Richmond","Rockland",
                    "Saratoga","Schenectady","Schoharie","Schuyler","Seneca",
                    "St.Lawrence","Steuben","Suffolk","Sullivan","Tioga","Tompkins",
                    "Ulster","Warren","Washington","Wayne","Westchester","Wyoming","Yates"),
    county_fips = c("001","003","005","007","009","011","013","015","017","019",
                    "021","023","025","027","029","031","033","035","037","039",
                    "041","043","045","047","049","051","053","055","057","059",
                    "061","063","065","067","069","071","073","075","077","079",
                    "081","083","085","087","091","093","095","097","099","089",
                    "101","103","105","107","109","111","113","115","117","119",
                    "121","123")
  )
  
  spot_check_counties <- c("Bronx", "Queens", "New York", "Kings", "Westchester")
  
  year_folders <- list.dirs(toshiba_base, recursive = FALSE) %>%
    .[grepl("NY_VoterFiles_\\d{4}$", basename(.))]
  
  summary_rows <- list()
  
  for (year_folder in sort(year_folders)) {
    year <- str_extract(basename(year_folder), "\\d{4}$")
    bisg_folder <- file.path(year_folder, "bisg_enhanced")
    
    if (!dir.exists(bisg_folder)) next
    
    bisg_files <- list.files(bisg_folder, pattern = "_bisg\\.csv$", full.names = TRUE)
    if (length(bisg_files) == 0) next
    
    # Use most recent file for the year
    latest_file <- bisg_files[which.max(file.info(bisg_files)$mtime)]
    cat("Year", year, "- using:", basename(latest_file), "\n")
    
    df <- fread(latest_file, select = c("SBOEID", "COUNTYCODE", "likely_hispanic"))
    
    # Join county names
    df <- df %>% left_join(ny_county_fips, by = "COUNTYCODE")
    
    # Overall stats
    total <- nrow(df)
    hispanic <- sum(df$likely_hispanic, na.rm = TRUE)
    pct_hispanic <- round(100 * hispanic / total, 1)
    
    # Spot check counties
    spot <- df %>%
      filter(county_name %in% spot_check_counties) %>%
      group_by(county_name) %>%
      summarise(pct = round(100 * mean(likely_hispanic, na.rm = TRUE), 1)) %>%
      pivot_wider(names_from = county_name, values_from = pct)
    
    summary_rows[[year]] <- tibble(
      Year = year,
      File = basename(latest_file),
      Total_Voters = total,
      Hispanic_Count = hispanic,
      Pct_Hispanic = pct_hispanic
    ) %>%
      bind_cols(spot)
  }
  
  summary_table <- bind_rows(summary_rows)
  
  cat("\n", strrep("=", 70), "\n")
  cat("BISG SUMMARY TABLE\n")
  cat(strrep("=", 70), "\n\n")
  print(summary_table)
  
  # Save
  write_csv(summary_table, 
            file.path(toshiba_base, "bisg_summary_table.csv"))
  cat("\nSaved to:", file.path(toshiba_base, "bisg_summary_table.csv"), "\n")
  
  return(summary_table)
}

# Run after all files are processed
summary_table_ny <- generate_bisg_summary()
