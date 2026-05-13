3. Updated R Logic for "Ghost Charts"
If you are using ggplot2 for your newsletter, here is the mental model for your code:

ggplot(data = clean_data, aes(x = date)) +
  # 1. Light "Ghost" line for raw data
  geom_line(aes(y = tri_county_unrate), color = "gray80", size = 0.5) +
  
  # 2. Bold "Trend" line for smoothed data
  geom_line(aes(y = tri_county_unrate_12ma), color = "#00274C", size = 1.2) +
  
  # 3. Highlight the most recent raw data point
  geom_point(data = slice_tail(clean_data, n = 1), 
             aes(y = tri_county_unrate), color = "red", size = 3) +
  
  labs(title = "Tri-County Unemployment: The Long-Term Trend",
       subtitle = "Blue line = 12-month average | Gray line = Monthly raw data")






—————————————
# YoY

library(tidyverse)
library(glue)

# 1. Calculate YoY for each metric
# This assumes 'clean_data' is your wide-format dataframe from the previous steps
report_metrics <- clean_data %>%
  arrange(date) %>%
  slice_tail(n = 13) %>% # Get the last 13 months to calculate YoY for the latest month
  mutate(across(where(is.numeric), 
                ~ (.x - lag(.x, 12)), 
                .names = "{.col}_yoy_raw")) %>%
  slice_tail(n = 1) # Keep only the most recent month for the report

# 2. Extract and format as text variables
# We use 'sprintf' to control decimals and 'glue' for the final sentence.

# Example: Tri-County Unemployment Rate Text
tc_unrate_val <- sprintf("%.1f%%", report_metrics$tri_county_unrate)
tc_unrate_yoy <- sprintf("%+.1f points", report_metrics$tri_county_unrate_yoy_raw)

txt_unemployment <- glue("The Tri-County unemployment rate currently stands at {tc_unrate_val}, ",
                         "representing a {tc_unrate_yoy} change compared to the same period last year.")

# Example: Manufacturing Location Quotient (LQ)
lq_val <- sprintf("%.2f", report_metrics$mfg_lq)
lq_trend <- ifelse(report_metrics$mfg_lq_yoy_raw > 0, "strengthening", "softening")

txt_lq_analysis <- glue("Michigan's manufacturing concentration remains robust with a Location Quotient of {lq_val}. ",
                        "The {lq_trend} trend in regional specialization indicates a unique labor demand profile.")

# 3. Print variables (or call them in your R Markdown/Quarto document)
print(txt_unemployment)
print(txt_lq_analysis)
