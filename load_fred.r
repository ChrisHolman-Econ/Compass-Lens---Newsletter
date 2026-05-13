 # Load FRED Data and Perform Transformations
# 1. SETUP
library(tidyverse)
library(fredr)
fredr_set_key("7c0771f29824ca86d0e7b282a9aa5e34")

# 2. DEFINE DATA SERIES
# I have updated these to the most reliable IDs for 2026 reporting
series_map <- c(
  "us_unrate"       = "UNRATE",
  "us_unemployed"   = "UNEMPLOY", # In Thousands
  "us_partic"       = "CIVPART",
  "us_mfg"          = "MANEMP",
  "us_total_jobs"   = "PAYEMS",
  "us_quits"        = "JTSQUR",
  "us_opens"        = "JTSJOL",   # In Thousands
  
  "mi_unrate"       = "MIURN",
  "mi_unemployed"   = "LAUST260000000000004", # Single Persons
  "mi_partic"       = "LBSSA26",
  "mi_mfg"          = "MIMFG",
  "mi_total_jobs"   = "MINA",
  "mi_opens"         = "JTSJOLMI", # In Thousands
  "mi_open_rate"    = "JTSJOR",   # Rate (%)
  
  "midwest_unemployed" = "MWUNEMP", # Fixed ID: Thousands
  "midwest_unrate"     = "CMWRUR", # Fixed ID: Rate (%)
  "midwest_quits"      = "JTS00MWQUR",
  "midwest_opens"      = "JTS00MWJOL", # In Thousands
  "midwest_open_rate"  = "JTS00MWJOR", # Rate (%)
  
  "oakland_unrate"   = "MIOAKL5URN",
  "washtenaw_unrate" = "MIWASH1URN",
  "livingston_unrate"= "MILIVI3URN",
  "oakland_emp"      = "LAUCN261250000000005",
  "washtenaw_emp"    = "LAUCN261610000000005",
  "livingston_emp"   = "LAUCN260930000000005",
  "oakland_lf"       = "MIOAKL5LFN",
  "washtenaw_lf"     = "MIWASH1LFN",
  "livingston_lf"    = "MILIVI3LFN"
)

# 3. PULL DATA
safe_fredr <- possibly(~fredr(series_id = .x, observation_start = as.Date("2000-01-01")), otherwise = NULL)

raw_data <- series_map %>%
  enframe(name = "friendly_name", value = "series_id") %>%
  mutate(data = map(series_id, ~{
    result <- safe_fredr(.x)
    if (!is.null(result)) { result %>% select(date, value) } else { NULL }
  })) %>%
  filter(!map_lgl(data, is.null)) %>%
  unnest(data)

# 4. TRANSFORMATIONS
clean_data <- raw_data %>%
  select(date, friendly_name, value) %>%
  # Fix the "stair-step" NAs: collapse different release dates into one monthly row
  group_by(date, friendly_name) %>%
  summarize(value = last(value), .groups = "drop") %>% 
  pivot_wider(names_from = friendly_name, values_from = value) %>%
  arrange(date) %>%
  mutate(
    # Tri-County Aggregates (The OWL Region)
    tri_county_total_emp = oakland_emp + washtenaw_emp + livingston_emp,
    tri_county_total_lf  = oakland_lf + washtenaw_lf + livingston_lf,
    tri_county_unrate    = ((tri_county_total_lf - tri_county_total_emp) / tri_county_total_lf) * 100,
    
    # Job Growth (YoY) - 12 month lag
    tri_county_growth_yoy = (tri_county_total_emp / lag(tri_county_total_emp, 12) - 1) * 100,
    
    # Manufacturing LQ
    mfg_lq = (mi_mfg / mi_total_jobs) / (us_mfg / us_total_jobs)
  )

# SAFE MATH FOR MISSING IDS (Midwest / MI Opens)
# We handle these separately so a missing FRED ID doesn't kill the whole script
if ("mi_open_rate" %in% colnames(clean_data) & "mi_unemployed" %in% colnames(clean_data)) {
  clean_data <- clean_data %>%
    mutate(
      mi_opens_est = (mi_open_rate / 100) * mi_total_jobs,
      mi_tightness = (mi_opens_est * 1000) / mi_unemployed
    )
}

if ("midwest_open_rate" %in% colnames(clean_data) & "midwest_unemployed" %in% colnames(clean_data)) {
  clean_data <- clean_data %>%
    mutate(
      mw_opens_est = (midwest_open_rate / 100) * (midwest_unemployed * 1000),
      mw_tightness = mw_opens_est / (midwest_unemployed * 1000)
    )
}
# 5. FINAL TABLE FOR NEWSLETTER
newsletter_table <- clean_data %>% 
  # any_of() prevents the "Column doesn't exist" error
  select(any_of(c("date", "us_unrate", "mi_unrate", "tri_county_unrate", 
                  "mi_tightness", "tri_county_growth_yoy"))) %>%
  tail(5)

print(newsletter_table)

# 6. Pivot back to Long Format for database storage
storage_data <- clean_data %>%
  pivot_longer(
    cols = -date, 
    names_to = "metric", 
    values_to = "value"
  ) %>%
  mutate(
    # Adding metadata columns for better database querying
    geo_level = case_when(
      str_detect(metric, "us_") ~ "National",
      str_detect(metric, "mi_") ~ "State",
      str_detect(metric, "tri_county|oakland|washtenaw|livingston") ~ "County/Regional",
      TRUE ~ "Regional"
    )
  ) %>%
  drop_na(value)

# Setup for Archiving
f_month <- format(Sys.Date(), "%m")
f_year  <- format(Sys.Date(), "%Y")
if (!dir.exists("data")) dir.create("data")

# 1. SAVE WIDE VERSION (For your Newsletter & Quick Look)
# This stays as clean_data so your local scripts don't break.
write_csv(clean_data, "data/labor_data_latest.csv")

# 2. SAVE LONG VERSION (For your Historical Archive & Database)
# We save storage_data here because it is "Tidy" and contains metadata.
write_csv(storage_data, paste0("data/labor_archive_", f_month, "_", f_year, ".csv"))

# 3. APPEND TO DUCKDB (Optional but recommended for Labor Lens)
 library(duckdb)
 con <- dbConnect(duckdb(), "data/labor_lens.duckdb")
 dbWriteTable(con, "historical_metrics", storage_data, append = TRUE)
 dbDisconnect(con, shutdown = TRUE)

message("Repository Updated: Latest Wide copy and Monthly Long archive saved.")
