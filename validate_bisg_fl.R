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
# ## first inspecting race codes
# fl_data <- fread("/Volumes/TOSHIBA EXT/FL_VoterFiles/FL_VoterFiles_2024/cleaned_data/2024.08.13_registration_clean.csv",
#                  select = c("NameLast", "Race", "ResidenceZipcode", "CountyCode"))
# 
# fl_prepared <- fl_data %>%
#   filter(!is.na(NameLast), !is.na(CountyCode)) %>%
#   mutate(surname = toupper(NameLast),
#          state = "FL") %>%
#   left_join(fl_county_fips, by = "CountyCode") %>%
#   mutate(county = county_fips) %>%
#   select(surname, county, state, Race)
# table(fl_sample$Race, useNA = "ifany")
# 
# ## FL Counties & County Codes ---
# fl_counties <- c(
#   "ALA","BAK","BAY","BRA","BRE","BRO","CAL","CHA","CIT","CLA",
#   "CLL","CLM","DAD","DES","DIX","DUV","ESC","FLA","FRA","GAD",
#   "GIL","GLA","GUL","HAM","HAR","HEN","HER","HIG","HIL","HOL",
#   "IND","JAC","JEF","LAF","LAK","LEE","LEO","LEV","LIB","MAD",
#   "MAN","MON","MRN","MRT","NAS","OKA","OKE","ORA","OSC","PAL",
#   "PAS","PIN","POL","PUT","SAN","SAR","SEM","STJ","STL","SUM",
#   "SUW","TAY","UNI","VOL","WAK","WAL","WAS"
# )
# 
# fl_county_fips <- tibble(
#   CountyCode = c(
#     "ALA","BAK","BAY","BRA","BRE","BRO","CAL","CHA","CIT","CLA",
#     "CLL","CLM","DAD","DES","DIX","DUV","ESC","FLA","FRA","GAD",
#     "GIL","GLA","GUL","HAM","HAR","HEN","HER","HIG","HIL","HOL",
#     "IND","JAC","JEF","LAF","LAK","LEE","LEO","LEV","LIB","MAD",
#     "MAN","MON","MRN","MRT","NAS","OKA","OKE","ORA","OSC","PAL",
#     "PAS","PIN","POL","PUT","SAN","SAR","SEM","STJ","STL","SUM",
#     "SUW","TAY","UNI","VOL","WAK","WAL","WAS"
#   ),
#   county_fips = c(
#     "001","003","005","007","009","011","013","015","017","019",
#     "021","023","086","027","029","031","033","035","037","039",
#     "041","043","045","047","049","051","053","055","057","059",
#     "061","063","065","067","069","071","073","075","077","079",
#     "081","087","083","085","089","091","093","095","097","099",
#     "101","103","105","107","113","115","113","109","111","119",
#     "121","123","125","127","129","131","133"
#   )
# )
# 
# setdiff(fl_counties, fl_county_fips$CountyCode)
# setdiff(fl_county_fips$CountyCode, fl_counties)
# 
# length(fl_counties)
# length(unique(fl_county_fips$CountyCode))
# 
# 
# ## now running BISG
# 
# config <- list(
#   base_path = "/Volumes/easystore",
#   clean_folder_name = "cleaned_data"
# )
# =============================================================================
# VALIDATE BISG ON FLORIDA DATA
# FL has actual race/ethnicity - use it to test BISG accuracy
# =============================================================================

validate_bisg_florida <- function(sample_size = 100000) {
  cat("\n", strrep("=", 70), "\n")
  cat("VALIDATING BISG PREDICTIONS ON FLORIDA DATA\n")
  cat(strrep("=", 70), "\n\n")
  
  # FL folder
  fl_folder <- "/Volumes/TOSHIBA EXT/FL_VoterFiles"
  
  # Grab any CSV with "Voter_Registration" and "_clean.csv"
  validation_files <- list.files(
    fl_folder, 
    pattern = "\\d{4}\\.\\d{2}\\.\\d{2}_registration_clean\\.csv$",
    full.names = TRUE,
    recursive = TRUE
  )
  
  if (length(validation_files) == 0) {
    stop("No FL Voter_History cleaned files found for validation")
  }
  
  # Use the latest by modified time
  validation_file <- validation_files[which.max(file.info(validation_files)$mtime)]
  cat("Using validation file:", basename(validation_file), "\n")
  
  # Read sample of FL data with actual race
  cat("Reading sample of", format(sample_size, big.mark = ","), "records...\n")
  
  fl_raw <- fread(validation_file, 
                  select = c("NameLast", "Race", "ResidenceZipcode",
                             "CountyCode"))
  fl_data <- fl_raw[sample(nrow(fl_raw), min(sample_size, nrow(fl_raw))), ]
  rm(fl_raw)
  
  # Prepare for BISG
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
  
  # Join the county FIPS to the voter data
  fl_prepared <- fl_data %>%
    filter(!is.na(NameLast), !is.na(CountyCode)) %>%
    mutate(surname = toupper(NameLast),
           state = "FL") %>%
    left_join(fl_county_fips, by = "CountyCode") %>%
    mutate(county = county_fips) %>%
    select(surname, county, state, Race)
  
  cat("Valid records for BISG:", format(nrow(fl_prepared), big.mark = ","), "\n\n")
  
  # Run BISG prediction
  cat("Running BISG predictions...\n")
  
  fl_predicted <- predict_race(
    voter.file = fl_prepared,
    surname.only = FALSE,
    census.geo = "county",
    census.key = NULL
  )
  
  # Assign predicted race as the category with highest probability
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
  
  # Standardize actual race for comparison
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
  # Calculate accuracy metrics
  cat("\n", strrep("-", 70), "\n")
  cat("VALIDATION RESULTS\n")
  cat(strrep("-", 70), "\n\n")
  
  # Overall accuracy
  overall_accuracy <- mean(fl_predicted$pred_race == fl_predicted$actual_race_std, na.rm = TRUE)
  cat("Overall Accuracy:", round(100 * overall_accuracy, 2), "%\n\n")
  
  # Accuracy by race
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
  
  # Hispanic-specific metrics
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
  cat("  - Of actual Hispanics, what % did we correctly identify?\n\n")
  
  cat("Precision:", round(100 * precision, 2), "%\n")
  cat("  - Of predicted Hispanics, what % are actually Hispanic?\n\n")
  
  cat("F1 Score:", round(f1_score, 3), "\n\n")
  
  cat("Confusion Matrix (Hispanic vs Non-Hispanic):\n")
  confusion <- table(
    Actual = ifelse(hispanic_actual, "Hispanic", "Non-Hispanic"),
    Predicted = ifelse(hispanic_pred, "Hispanic", "Non-Hispanic")
  )
  print(confusion)
  
  cat("\n\nPrediction Probability Distribution:\n")
  prob_summary <- fl_predicted %>%
    filter(actual_race_std == "Hispanic") %>%
    summarise(
      Mean_Prob = mean(pred.his, na.rm = TRUE),
      Median_Prob = median(pred.his, na.rm = TRUE),
      SD_Prob = sd(pred.his, na.rm = TRUE),
      Min_Prob = min(pred.his, na.rm = TRUE),
      Max_Prob = max(pred.his, na.rm = TRUE)
    )
  
  cat("For actual Hispanics, Hispanic probability:\n")
  print(prob_summary)
  
  # Save validation results
  output_dir <- "/Volumes/TOSHIBA EXT/FL_VoterFiles/bisg_validation"
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  
  write_csv(fl_predicted, file.path(output_dir, "bisg_validation_results.csv"))
  write_csv(accuracy_by_race, file.path(output_dir, "accuracy_by_race.csv"))
  
  cat("\n\nValidation results saved to:", output_dir, "\n")
  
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
# APPLY BISG TO NEW YORK DATA
# =============================================================================
apply_bisg_to_ny_file <- function(file_path, output_path) {
  cat("\n  Processing:", basename(file_path), "\n")
  
  # NY internal code to FIPS lookup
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
                              "RZIP5",
                              "COUNTYCODE",
                              "ENROLLMENT",
                              "DOB", "GENDER", "STATUS"))
  
  cat("    Records:", format(nrow(ny_data), big.mark = ","), "\n")
  ny_data <- ny_data %>% distinct(SBOEID, .keep_all = TRUE)
  # Prepare for BISG
  ny_prepared <- ny_data %>%
    filter(!is.na(LASTNAME), !is.na(COUNTYCODE)) %>%
    mutate(
      surname = toupper(LASTNAME),
      zcta = RZIP5,
      county = ny_county_fips$county_fips[match(COUNTYCODE, ny_county_fips$COUNTYCODE)],
      state = "NY"
    ) %>%
    filter(!is.na(county))
  
  # Check mapping coverage
  unmatched <- sum(is.na(ny_county_fips$county_fips[match(ny_data$COUNTYCODE, ny_county_fips$COUNTYCODE)]))
  if (unmatched > 0) {
    cat("    WARNING:", unmatched, "records had unmapped county codes\n")
  }
  
  cat("    Valid for BISG:", format(nrow(ny_prepared), big.mark = ","), "\n")
  
  # Run BISG in batches to avoid memory issues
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
  
  # Assign race categories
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
  
  # Join predictions back to original data
  ny_with_race <- bind_cols(
    ny_prepared %>% select(SBOEID),
    ny_predicted %>% select(pred_race, pred.his, pred.whi, pred.bla,
                            pred.asi, pred.oth, pred_prob, likely_hispanic,
                            very_likely_hispanic)
  ) %>%
    right_join(ny_data, by = "SBOEID")
  
  # Save output
  dir.create(dirname(output_path), showWarnings = FALSE, recursive = TRUE)
  fwrite(ny_with_race, output_path)
  
  if (file.exists(output_path)) {
    cat("    [SAVED]", basename(output_path), "\n")
  } else {
    cat("    [WARNING] File not saved:", output_path, "\n")
  }
  
  # Summary stats
  hispanic_count <- sum(ny_with_race$likely_hispanic, na.rm = TRUE)
  hispanic_pct <- 100 * hispanic_count / nrow(ny_with_race)
  
  cat("    Hispanic predictions:", format(hispanic_count, big.mark = ","),
      "(", round(hispanic_pct, 2), "%)\n")
  
  return(hispanic_count)
}
# =============================================================================
# QUICK START WORKFLOW
# =============================================================================

# new config
# config$fl_path <- "/Volumes/TOSHIBA EXT/FL_VoterFiles"

# validate BISG on Florida data first
# validation_results <- validate_bisg_florida(sample_size = 100000)

# see validation metrics
# print(validation_results$hispanic_metrics)

# apply to NY data
# bisg_results <- apply_bisg_to_all_ny()

## # =============================================================================
# VALIDATE NY COUNTY MAPPING
# =============================================================================
# 
# validate_ny_county_mapping <- function(sample_size = 100000) {
#   cat("\n", strrep("=", 70), "\n")
#   cat("VALIDATING NY COUNTY MAPPING\n")
#   cat(strrep("=", 70), "\n\n")
#   
#   ny_county_fips <- tibble(
#     COUNTYCODE = c(1,2,3,4,5,6,7,8,9,10,
#                    11,12,13,14,15,16,17,18,19,20,
#                    21,22,23,24,25,26,27,28,29,30,
#                    31,32,33,34,35,36,37,38,39,40,
#                    41,42,43,44,45,46,47,48,49,50,
#                    51,52,53,54,55,56,57,58,59,60,
#                    61,62),
#     county_name = c("Albany","Allegany","Bronx","Broome","Cattaraugus","Cayuga",
#                     "Chautauqua","Chemung","Chenango","Clinton","Columbia","Cortland",
#                     "Delaware","Dutchess","Erie","Essex","Franklin","Fulton","Genesee",
#                     "Greene","Hamilton","Herkimer","Jefferson","Kings","Lewis",
#                     "Livingston","Madison","Monroe","Montgomery","Nassau","New York",
#                     "Niagara","Oneida","Onondaga","Ontario","Orange","Orleans","Oswego",
#                     "Otsego","Putnam","Queens","Rensselaer","Richmond","Rockland",
#                     "Saratoga","Schenectady","Schoharie","Schuyler","Seneca",
#                     "St.Lawrence","Steuben","Suffolk","Sullivan","Tioga","Tompkins",
#                     "Ulster","Warren","Washington","Wayne","Westchester","Wyoming","Yates"),
#     county_fips = c("001","003","005","007","009","011","013","015","017","019",
#                     "021","023","025","027","029","031","033","035","037","039",
#                     "041","043","045","047","049","051","053","055","057","059",
#                     "061","063","065","067","069","071","073","075","077","079",
#                     "081","083","085","087","091","093","095","097","099","089",
#                     "101","103","105","107","109","111","113","115","117","119",
#                     "121","123")
#   )
#   
#   # Find most recent NY cleaned file
#   ny_base <- file.path(config$base_path, "NY_VoterFiles")
#   ny_files <- list.files(ny_base, pattern = "_clean\\.csv$",
#                          recursive = TRUE, full.names = TRUE)
#   
#   if (length(ny_files) == 0) stop("No cleaned NY files found")
#   
#   ny_file <- ny_files[which.max(file.info(ny_files)$mtime)]
#   cat("Using file:", basename(ny_file), "\n\n")
#   
#   # Load and random sample
#   cat("Reading sample of", format(sample_size, big.mark = ","), "records...\n")
#   ny_raw <- fread(ny_file, select = c("LASTNAME", "COUNTYCODE", "RZIP5"))
#   ny_sampled <- ny_raw[sample(nrow(ny_raw), min(sample_size, nrow(ny_raw))), ]
#   rm(ny_raw)
#   
#   # Check for unmapped codes
#   missing_codes <- setdiff(ny_sampled$COUNTYCODE, ny_county_fips$COUNTYCODE)
#   if (length(missing_codes) > 0) {
#     cat("WARNING - unmapped county codes found:", missing_codes, "\n")
#   } else {
#     cat("All county codes matched successfully\n\n")
#   }
#   
#   # Join and check match rate
#   ny_joined <- ny_sampled %>%
#     left_join(ny_county_fips, by = "COUNTYCODE")
#   
#   cat("Match rate:\n")
#   ny_joined %>%
#     summarise(
#       matched = sum(!is.na(county_fips)),
#       unmatched = sum(is.na(county_fips)),
#       match_pct = round(100 * matched / n(), 2)
#     ) %>%
#     print()
#   
#   # Check record counts by county look sensible
#   cat("\nRecord counts by county (should reflect NY population):\n")
#   ny_joined %>%
#     count(county_name, county_fips) %>%
#     arrange(desc(n)) %>%
#     as_tibble() %>%
#     print(n = 62)
#   
#   ny_county_fips %>% 
#    filter(COUNTYCODE %in% c(24, 25, 31)) %>%
#    arrange(COUNTYCODE) %>% print()
#   
#   table(ny_county_fips$county_fips)
#   
#   return(list(
#     mapping = ny_county_fips,
#     sample = ny_joined
#   ))
# }
# 
# # Run it
# # ny_mapping_check <- validate_ny_county_mapping()
# 
# 
# #### TESTING ON ONE NY FILE FIRST ------
# 
# test_input <- list.files(
#   file.path(config$base_path, "NY_VoterFiles"),
#   pattern = "_clean\\.csv$",
#   recursive = TRUE,
#   full.names = TRUE
# )[1]
# 
# test_output <- file.path("/Volumes/TOSHIBA EXT/NY_VoterFiles/test_bisg_output.csv")
# 
# apply_bisg_to_ny_file(test_input, test_output)

## Running on all NY Files --- 


