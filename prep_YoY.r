# Libraries
library(tidyverse)
library(readr)
library(glue)
library(slider)

# 1. Load Data
raw_archive <- read_csv("data/labor_data_latest.csv") %>%
  arrange(date) %>%
  mutate(tri_county_unrate_12ma = slide_dbl(tri_county_unrate, mean, .before = 11, .complete = TRUE))

# 2. Identify the 'Reference Month'
report_ready <- raw_archive %>%
  drop_na(tri_county_unrate) 

# 3. YoY Calculations for the Latest Month
report_metrics <- report_ready %>%
  slice_tail(n = 13) %>% 
  mutate(
    # Percent Change for Employment Counts/LQ (Corrected Formula)
    across(where(is.numeric), 
           ~ ((.x / lag(.x, 12)) - 1) * 100, 
           .names = "{.col}_pct_chg_yoy"),
    
    # Percentage Point Change for Rates (Standard subtraction)
    tri_county_unrate_diff_yoy = tri_county_unrate - lag(tri_county_unrate, 12)
  ) %>%
  slice_tail(n = 1)

report_metrics <- report_metrics %>%
  mutate(across(where(is.numeric), 
                list(fmt = ~sprintf("%.1f%%", .x)), 
                .names = "{.col}_fmt"))

# unbox the metrics into the global environment for easy access in your newsletter script
list2env(report_metrics, envir = .GlobalEnv)


# 4. Analysis Blocks
# These blocks combine your formatted variables with your professional insight.

urate_analysis <- glue(
  "The Tri-County unemployment rate for {format(date, '%B %Y')} stands at {tri_county_unrate_fmt}. ",
  "This represents a {tri_county_unrate_diff_yoy_fmt} shift from the same period last year. ",
  "In comparison, the National rate is {us_unrate_fmt}, while Michigan overall sits at {mi_unrate_fmt}."
)

lq_analysis <- glue(
  "The manufacturing Location Quotient (LQ) is currently {mfg_lq_fmt}. ",
  "A reading of {mfg_lq_fmt} indicates that our regional manufacturing concentration is ",
  "{ifelse(mfg_lq > 1.2, 'significantly higher than', 'on par with')} the national average, ",
  "highlighting a {mfg_lq_pct_chg_yoy_fmt} change in specialization over the last 12 months."
)

emp_analysis <- glue(
  "Total regional employment has seen a {mfg_employment_pct_chg_yoy_fmt} change year-over-year. ",
  "The 12-month moving average (currently {tri_county_unrate_12ma_fmt}) suggests a ",
  "{ifelse(tri_county_unrate < tri_county_unrate_12ma, 'strengthening', 'softening')} trend in the local labor market."
)

# --- Section 1: Pulse ---
pulse_analysis <- glue(
  "Regional labor health remains {ifelse(tri_county_unrate < mi_unrate, 'robust', 'strained')}. ",
  "While the US rate is {us_unrate_fmt}, the Tri-County area sits at {tri_county_unrate_fmt}. ",
  "Within the corridor, Livingston ({livingston_unrate_fmt}) and Oakland ({oakland_unrate_fmt}) ",
  "continue to show distinct trends relative to the state average of {mi_unrate_fmt}."
)

# --- Section 2: Momentum ---
momentum_analysis <- glue(
  "Manufacturing continues to be a regional anchor with a Location Quotient of {mfg_lq_fmt}. ",
  "Total regional employment growth is currently {tri_county_growth_yoy_fmt}, ",
  "reflecting a {ifelse(mfg_employment_pct_chg_yoy > 0, 'steady expansion', 'period of consolidation')}."
)

# --- Section 3: Tug-of-War ---
talent_analysis <- glue(
  "The 'Talent Tug-of-War' remains active. Michigan's labor tightness is {mi_tightness_fmt} ",
  "(job openings per unemployed person). With Midwest quits at {midwest_quits_fmt}, ",
  "employers are facing {ifelse(mi_tightness > 1.2, 'significant', 'moderate')} pressure to retain staff."
)



# 4. Extract and Format Text Variables
tc_unrate_val <- sprintf("%.1f%%", report_metrics$tri_county_unrate)

# OPTION A: Using Percentage Points (Recommended for Rates)
tc_unrate_diff <- sprintf("%+.1f points", report_metrics$tri_county_unrate_diff_yoy)

# OPTION B: Using % Change (What you asked for)
tc_unrate_pct <- sprintf("%+.1f%%", report_metrics$tri_county_unrate_pct_chg_yoy)

txt_unemployment <- glue("The Tri-County unemployment rate currently stands at {tc_unrate_val}, ",
                         "representing a {tc_unrate_diff} change compared to the same period last year.")

# LQ Logic - Fixed variable names
lq_val <- sprintf("%.2f", report_metrics$mfg_lq)
lq_trend <- ifelse(report_metrics$mfg_lq_pct_chg_yoy > 0, "strengthening", "softening")

txt_lq_analysis <- glue("Michigan's manufacturing concentration remains robust with a Location Quotient of {lq_val}. ",
                        "The {lq_trend} trend in regional specialization indicates a {sprintf('%+.1f%%', report_metrics$mfg_lq_pct_chg_yoy)} change.")

# Print text results
print(txt_unemployment)
print(txt_lq_analysis)

# 5. Visualization (Unchanged logic, just fixed the data source reference)
last_local_date <- raw_archive %>% 
  filter(!is.na(tri_county_unrate)) %>% 
  summarize(max_date = max(date)) %>% 
  pull(max_date)

ggplot(data = raw_archive, aes(x = date)) +
  geom_line(aes(y = tri_county_unrate), color = "gray80", linewidth = 0.5) +
  geom_line(aes(y = tri_county_unrate_12ma), color = "#00274C", linewidth = 1.2) +
  geom_line(aes(y = us_unrate), color = "gray50", linetype = "dashed", linewidth = 0.5) +
  geom_point(data = filter(raw_archive, date == last_local_date), 
             aes(y = tri_county_unrate), color = "red", size = 3) +
  labs(title = "Tri-County Unemployment: Structural Trend",
       subtitle = glue("Solid: Local (Through {format(last_local_date, '%b %Y')}) | Blue: 12mo Moving Average | Dashed: National Flash"),
       x = NULL, y = "Rate (%)") +
  theme_minimal()

print(report_metrics)
