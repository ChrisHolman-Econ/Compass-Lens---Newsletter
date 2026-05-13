# Smooth trend Line
clean_data <- clean_data %>%
  mutate(
    # Create smooth trendlines for the counties
    oakland_unrate_smooth = zoo::rollmean(oakland_unrate, k = 12, fill = NA, align = "right"),
    tri_county_unrate_smooth = zoo::rollmean(tri_county_unrate, k = 12, fill = NA, align = "right"),
    
    # Calculate YoY change (The "Gold Standard" for unadjusted data)
    tri_county_unrate_yoy_change = tri_county_unrate - lag(tri_county_unrate, 12)
  )
