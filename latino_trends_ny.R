# =============================================================================
# NY LATINO VOTER TRENDS
# =============================================================================

library(tidyverse)
library(data.table)

toshiba_base <- "/Volumes/TOSHIBA EXT/NY_VoterFiles"
output_dir   <- file.path(toshiba_base, "figures")
dir.create(output_dir, showWarnings = FALSE)

# =============================================================================
# STEP 1: BUILD TRENDS TABLE
# =============================================================================

ny_county_fips <- tibble(
  COUNTYCODE = 1:62,
  county_name = c("Albany","Allegany","Bronx","Broome","Cattaraugus","Cayuga",
                  "Chautauqua","Chemung","Chenango","Clinton","Columbia","Cortland",
                  "Delaware","Dutchess","Erie","Essex","Franklin","Fulton","Genesee",
                  "Greene","Hamilton","Herkimer","Jefferson","Kings","Lewis",
                  "Livingston","Madison","Monroe","Montgomery","Nassau","New York",
                  "Niagara","Oneida","Onondaga","Ontario","Orange","Orleans","Oswego",
                  "Otsego","Putnam","Queens","Rensselaer","Richmond","Rockland",
                  "Saratoga","Schenectady","Schoharie","Schuyler","Seneca",
                  "St.Lawrence","Steuben","Suffolk","Sullivan","Tioga","Tompkins",
                  "Ulster","Warren","Washington","Wayne","Westchester","Wyoming","Yates")
)

active_codes <- c("ACTIVE", "A", "AM", "AF", "AP", "AU")
spot_counties <- c("Bronx", "Queens", "Kings", "New York", "Westchester")

bisg_files <- list.files(toshiba_base,
                         pattern = "_bisg\\.csv$",
                         recursive = TRUE,
                         full.names = TRUE) %>% sort()

all_rows <- map_dfr(bisg_files, function(f) {
  cat("Processing:", basename(f), "\n")
  
  date_str   <- str_extract(basename(f), "\\d{4}\\.\\d{2}\\.\\d{2}")
  file_date  <- as.Date(date_str, format = "%Y.%m.%d")
  
  tryCatch({
    df <- fread(f, select = c("SBOEID", "COUNTYCODE", "ENROLLMENT",
                              "STATUS", "likely_hispanic", "very_likely_hispanic")) %>%
      distinct(SBOEID, .keep_all = TRUE) %>%
      left_join(ny_county_fips, by = "COUNTYCODE") %>%
      mutate(is_active  = STATUS %in% active_codes,
             is_latino  = likely_hispanic == TRUE)
    
    # Active Latino subset for party breakdown
    active_latino <- df %>% filter(is_active, is_latino)
    n_active_latino <- nrow(active_latino)
    
    # County spot check - active latinos only
    county_pcts <- df %>%
      filter(is_active, county_name %in% spot_counties) %>%
      group_by(county_name) %>%
      summarise(pct = round(100 * mean(is_latino, na.rm = TRUE), 1), .groups = "drop") %>%
      pivot_wider(names_from = county_name, values_from = pct)
    
    tibble(
      file                      = basename(f),
      date                      = file_date,
      # Total counts
      total_voters              = nrow(df),
      total_active              = sum(df$is_active, na.rm = TRUE),
      latino_all                = sum(df$is_latino, na.rm = TRUE),
      latino_active             = n_active_latino,
      latino_high_conf          = sum(df$very_likely_hispanic, na.rm = TRUE),
      # Key percentages
      pct_latino_all            = round(100 * sum(df$is_latino) / nrow(df), 2),
      pct_latino_who_are_active = round(100 * n_active_latino / sum(df$is_latino), 1),
      # Party breakdown - active Latinos only
      pct_DEM = round(100 * sum(active_latino$ENROLLMENT == "DEM") / n_active_latino, 2),
      pct_REP = round(100 * sum(active_latino$ENROLLMENT == "REP") / n_active_latino, 2),
      pct_BLK = round(100 * sum(active_latino$ENROLLMENT == "BLK") / n_active_latino, 2),
      pct_WFP = round(100 * sum(active_latino$ENROLLMENT == "WOR") / n_active_latino, 2),
      pct_IND = round(100 * sum(active_latino$ENROLLMENT == "IND") / n_active_latino, 2),
      pct_CON = round(100 * sum(active_latino$ENROLLMENT == "CON") / n_active_latino, 2),
      pct_OTH = round(100 * sum(active_latino$ENROLLMENT == "OTH") / n_active_latino, 2),
      # Raw party counts
      n_DEM   = sum(active_latino$ENROLLMENT == "DEM"),
      n_REP   = sum(active_latino$ENROLLMENT == "REP"),
      n_BLK   = sum(active_latino$ENROLLMENT == "BLK"),
      n_WFP   = sum(active_latino$ENROLLMENT == "WOR"),
      n_IND   = sum(active_latino$ENROLLMENT == "IND"),
      n_CON   = sum(active_latino$ENROLLMENT == "CON")
    ) %>%
      bind_cols(county_pcts)
    
  }, error = function(e) {
    cat("  ERROR:", e$message, "\n")
    NULL
  })
})

# Save
write_csv(all_rows, file.path(toshiba_base, "latino_voter_trends.csv"))
cat("Trends table saved\n")

# =============================================================================
# STEP 2: PREP PLOT DATA
# =============================================================================

trends <- read_csv(file.path(toshiba_base, "latino_voter_trends.csv"))

# Party long - active Latinos only, drop near-zero parties
party_long <- trends %>%
  select(date, pct_DEM, pct_REP, pct_BLK, pct_WFP, pct_IND, pct_CON) %>%
  pivot_longer(-date, names_to = "party", values_to = "pct") %>%
  filter(!is.na(pct), pct > 0.5) %>%
  mutate(party = case_when(
    party == "pct_DEM" ~ "Democrat",
    party == "pct_REP" ~ "Republican",
    party == "pct_BLK" ~ "Unenrolled",
    party == "pct_WFP" ~ "Working Families",
    party == "pct_IND" ~ "Independence",
    party == "pct_CON" ~ "Conservative"
  ))

# County long
county_long <- trends %>%
  select(date, any_of(c("Bronx","Queens","Kings","New York","Westchester"))) %>%
  pivot_longer(-date, names_to = "county", values_to = "pct") %>%
  filter(!is.na(pct))

# =============================================================================
# STEP 3: FIGURES
# =============================================================================

# Figure 1: Total Latino registered voters over time
p1 <- ggplot(trends, aes(x = date, y = latino_all)) +
  geom_line(color = "#2166ac", linewidth = 1) +
  geom_point(color = "#2166ac", size = 2) +
  scale_y_continuous(labels = scales::comma) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Latino Registered Voters in New York State",
    subtitle = "BISG predictions, 2018-2024",
    x = NULL, y = "Estimated Latino Registered Voters",
    caption  = "Source: NY Board of Elections. Latino identification via BISG (wru)."
  ) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank())

ggsave(file.path(output_dir, "fig1_latino_total.png"), p1, width = 10, height = 6, dpi = 300)

# Figure 2: % of registered Latinos who are active
p2 <- ggplot(trends, aes(x = date, y = pct_latino_who_are_active)) +
  geom_line(color = "#2166ac", linewidth = 1) +
  geom_point(color = "#2166ac", size = 2) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Active Registration Rate Among Latino Voters in New York State",
    subtitle = "Share of registered Latinos with active status, 2018-2024",
    x = NULL, y = "% of Registered Latinos Who Are Active",
    caption  = "Source: NY Board of Elections. Latino identification via BISG (wru)."
  ) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank())

ggsave(file.path(output_dir, "fig2_latino_active_rate.png"), p2, width = 10, height = 6, dpi = 300)

# Figure 3: Party breakdown among active Latino voters
p3 <- ggplot(party_long, aes(x = date, y = pct, color = party)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = c(
    "Democrat"         = "#2166ac",
    "Republican"       = "#d6604d",
    "Unenrolled"       = "#737373",
    "Working Families" = "#9970ab",
    "Independence"     = "#f4a582",
    "Conservative"     = "#b2182b"
  )) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Party Enrollment Among Active Latino Registered Voters",
    subtitle = "New York State, 2018-2024",
    x = NULL, y = "% of Active Latino Registered Voters",
    color    = "Party",
    caption  = "Source: NY Board of Elections. Latino identification via BISG (wru)."
  ) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank())

ggsave(file.path(output_dir, "fig3_latino_party.png"), p3, width = 10, height = 6, dpi = 300)

# Figure 4: Latino share by key county
p4 <- ggplot(county_long, aes(x = date, y = pct, color = county)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Latino Share of Active Registered Voters by County",
    subtitle = "Key New York Counties, 2018-2024",
    x = NULL, y = "% Latino Active Registered Voters",
    color    = "County",
    caption  = "Source: NY Board of Elections. Latino identification via BISG (wru)."
  ) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank())

ggsave(file.path(output_dir, "fig4_latino_by_county.png"), p4, width = 10, height = 6, dpi = 300)

cat("All figures saved to:", output_dir, "\n")


######## FLORIDA FILES -----
# =============================================================================
# FL LATINO VOTER TRENDS
# =============================================================================

fl_base    <- "/Volumes/TOSHIBA EXT/FL_VoterFiles"
output_dir <- file.path(fl_base, "figures")
dir.create(output_dir, showWarnings = FALSE)

# Policy events for plots
policy_events <- tribble(
  ~date,                     ~label,
  as.Date("2019-01-08"),     "DeSantis\nTakes Office",
  as.Date("2020-07-01"),     "SB664",
  as.Date("2021-06-19"),     "SB168",
  as.Date("2022-09-14"),     "Martha's\nVineyard",
  as.Date("2023-05-10"),     "SB1718"
)

# =============================================================================
# STEP 1: BUILD TRENDS TABLE
# =============================================================================

all_rows <- map_dfr(fl_files, function(f) {
  cat("Processing:", basename(f), "\n")
  
  date_str  <- str_extract(basename(f), "\\d{4}\\.\\d{2}\\.\\d{2}")
  file_date <- as.Date(date_str, format = "%Y.%m.%d")
  
  tryCatch({
    df <- fread(f, select = c("VoterID", "PartyAffiliation", "Race",
                              "VoterStatus", "IsActive", "CountyCode")) %>%
      distinct(VoterID, .keep_all = TRUE) %>%
      mutate(
        is_active = IsActive == TRUE,
        is_latino = Race == 4
      )
    
    # Active Latino subset for party breakdown
    active_latino  <- df %>% filter(is_active, is_latino)
    n_active_latino <- nrow(active_latino)
    
    tibble(
      file                      = basename(f),
      date                      = file_date,
      # Total counts
      total_voters              = nrow(df),
      total_active              = sum(df$is_active, na.rm = TRUE),
      latino_all                = sum(df$is_latino, na.rm = TRUE),
      latino_active             = n_active_latino,
      # Key percentages
      pct_latino_all            = round(100 * sum(df$is_latino) / nrow(df), 2),
      pct_latino_who_are_active = round(100 * n_active_latino / sum(df$is_latino), 1),
      # Party breakdown - active Latinos only
      pct_DEM = round(100 * sum(active_latino$PartyAffiliation == "DEM") / n_active_latino, 2),
      pct_REP = round(100 * sum(active_latino$PartyAffiliation == "REP") / n_active_latino, 2),
      pct_NPA = round(100 * sum(active_latino$PartyAffiliation == "NPA") / n_active_latino, 2),
      pct_OTH = round(100 * sum(active_latino$PartyAffiliation == "OTH") / n_active_latino, 2),
      # Raw party counts - active Latinos only
      n_DEM   = sum(active_latino$PartyAffiliation == "DEM"),
      n_REP   = sum(active_latino$PartyAffiliation == "REP"),
      n_NPA   = sum(active_latino$PartyAffiliation == "NPA"),
      n_OTH   = sum(active_latino$PartyAffiliation == "OTH")
    )
    
  }, error = function(e) {
    cat("  ERROR:", e$message, "\n")
    NULL
  })
})

# Save
write_csv(all_rows, file.path(fl_base, "fl_latino_voter_trends.csv"))
cat("FL trends table saved\n")
print(all_rows)

# =============================================================================
# STEP 2: PREP PLOT DATA
# =============================================================================

fl_trends <- read_csv(file.path(fl_base, "fl_latino_voter_trends.csv"))

# Party long - active Latinos only
party_long <- fl_trends %>%
  select(date, pct_DEM, pct_REP, pct_NPA, pct_OTH) %>%
  pivot_longer(-date, names_to = "party", values_to = "pct") %>%
  filter(!is.na(pct), pct > 0.5) %>%
  mutate(party = case_when(
    party == "pct_DEM" ~ "Democrat",
    party == "pct_REP" ~ "Republican",
    party == "pct_NPA" ~ "Unaffiliated (NPA)",
    party == "pct_OTH" ~ "Other"
  ))

# =============================================================================
# STEP 3: FIGURES
# =============================================================================

# Helper to add policy event lines
add_policy_lines <- function(p, y_range) {
  p +
    geom_vline(data = policy_events,
               aes(xintercept = date),
               linetype = "dashed", color = "grey20", linewidth = 0.7) +
    geom_text(data = policy_events,
              aes(x = date, y = y_range, label = label),
              hjust = -0.1, vjust = 1, size = 3,
              color = "grey20", inherit.aes = FALSE)
}

# Figure 1: Total Latino registered voters over time
p1 <- ggplot(fl_trends, aes(x = date, y = latino_all)) +
  geom_line(color = "#2166ac", linewidth = 1) +
  geom_point(color = "#2166ac", size = 2) +
  scale_y_continuous(labels = scales::comma) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Latino Registered Voters in Florida",
    subtitle = "2017-2024",
    x = NULL, y = "Latino Registered Voters",
    caption  = "Source: FL Division of Elections voter files."
  ) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank())

p1 <- add_policy_lines(p1, max(fl_trends$latino_all) * 0.95)
ggsave(file.path(output_dir, "fig1_fl_latino_total.png"), p1, width = 10, height = 6, dpi = 300)

# Figure 2: % of registered Latinos who are active
p2 <- ggplot(fl_trends, aes(x = date, y = pct_latino_who_are_active)) +
  geom_line(color = "#2166ac", linewidth = 1) +
  geom_point(color = "#2166ac", size = 2) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Active Registration Rate Among Latino Voters in Florida",
    subtitle = "Share of registered Latinos with active status, 2017-2024",
    x = NULL, y = "% of Registered Latinos Who Are Active",
    caption  = "Source: FL Division of Elections voter files."
  ) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank())

p2 <- add_policy_lines(p2, max(fl_trends$pct_latino_who_are_active) * 0.95)
ggsave(file.path(output_dir, "fig2_fl_latino_active_rate.png"), p2, width = 10, height = 6, dpi = 300)

# Figure 3: Party breakdown among active Latino voters
p3 <- ggplot(party_long, aes(x = date, y = pct, color = party)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = c(
    "Democrat"           = "#2166ac",
    "Republican"         = "#d6604d",
    "Unaffiliated (NPA)" = "lightblue",
    "Other"              = "#d9d9d9"
  )) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Party Affiliation Among Active Latino Registered Voters",
    subtitle = "Florida, 2017-2024",
    x = NULL, y = "% of Active Latino Registered Voters",
    color    = "Party",
    caption  = "Source: FL Division of Elections voter files."
  ) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank())

p3 <- add_policy_lines(p3, max(party_long$pct) * 0.95)
ggsave(file.path(output_dir, "fig3_fl_latino_party.png"), p3, width = 10, height = 6, dpi = 300)

cat("All FL figures saved to:", output_dir, "\n")
p1
p2
p3