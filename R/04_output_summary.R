# EAS 345 - NYS Real Estate Affordability Project
# Sam Islam
# Part 4 - Output Design and User Reporting

library(dplyr)

# Calculate average statistics for affordable properties
affordable_summary <- results %>%
  group_by(user_id, county) %>%
  summarise(
    avg_price = mean(price, na.rm = TRUE),
    avg_beds = mean(beds, na.rm = TRUE),
    avg_baths = mean(baths, na.rm = TRUE),
    avg_sqft = mean(sqft, na.rm = TRUE),
    median_sqft = median(sqft, na.rm = TRUE),
    avg_monthly = mean(monthly_total, na.rm = TRUE),
    .groups = "drop"
  )

print(affordable_summary)

# Find the most common affordable property type
common_type <- results %>%
  filter(!is.na(property_type)) %>%
  count(user_id, county, property_type) %>%
  group_by(user_id, county) %>%
  slice_max(order_by = n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(user_id, county, common_property_type = property_type)

print(common_type)

# Combine Palmer's statistics with our statistics
final_report <- county_comparison %>%
  left_join(affordable_summary, by = c("user_id", "county")) %>%
  left_join(common_type, by = c("user_id", "county")) %>%
  arrange(user_id, county_rank)

print(final_report)
dim(final_report)

# Create the county affordability report
county_report <- final_report %>%
  transmute(
    Rank = county_rank,
    County = county,
    `Eligible Houses` = n_listings,
    `Affordable Houses` = n_affordable,
    `Affordability (%)` = round(pct_affordable * 100, 2),
    `Average Price ($)` = round(avg_price, 2),
    `Minimum Price ($)` = lowest_price,
    `Median Price ($)` = median_price,
    `Maximum Price ($)` = highest_price,
    `Average Bedrooms` = round(avg_beds, 2),
    `Average Bathrooms` = round(avg_baths, 2),
    `Average Sqft` = round(avg_sqft, 0),
    `Median Sqft` = round(median_sqft, 0),
    `Average Monthly Cost ($)` = round(avg_monthly, 2),
    `Most Common Property Type` = tools::toTitleCase(
      gsub("_", " ", common_property_type)
    )
  )

View(county_report)

# Summarize the user's financial inputs
user_summary <- users %>%
  transmute(
    `Down Payment ($)` = down_payment,
    `Maximum Monthly Payment ($)` = max_monthly_payment,
    `Minimum Bedrooms` = min_beds
  )

View(user_summary)

# Create Excel workbook
library(openxlsx)

wb <- createWorkbook()

addWorksheet(wb, "User Inputs")
addWorksheet(wb, "County Comparison")
# Write both tables to Excel
writeData(wb, "User Inputs", user_summary)
writeData(wb, "County Comparison", county_report)

# Adjust column widths
setColWidths(wb, "User Inputs", cols = 1:3, widths = 35)
setColWidths(wb, "County Comparison", cols = 1:15, widths = 30)

# Save the Excel file
saveWorkbook(
  wb,
  "Housing_Affordability_Report.xlsx",
  overwrite = TRUE
)
# Allow the user to select a county
available_counties <- unique(final_report$county)

repeat {
  selected_county <- readline(
    prompt = "Enter your preferred county: "
  )
  
  county_index <- match(
    sub(" county$", "", tolower(trimws(selected_county))),
    sub(" county$", "", tolower(available_counties))
  )
  
  if (!is.na(county_index)) {
    selected_county <- available_counties[county_index]
    break
  }
  
  cat("Invalid county. Please try again.\n")
}

cat("Selected county:", selected_county, "\n")
# Generate individual property report
property_report <- results %>%
  filter(county == selected_county) %>%
  arrange(monthly_total) %>%
  transmute(
    Street = street,
    Unit = unit,
    City = city,
    County = county,
    `Property Type` = property_type,
    `Price ($)` = price,
    Bedrooms = beds,
    Bathrooms = baths,
    `Square Feet` = sqft,
    `Monthly Mortgage ($)` = round(monthly_pi, 2),
    `Monthly Tax ($)` = round(monthly_tax, 2),
    `Monthly HOA ($)` = round(monthly_hoa, 2),
    `Monthly Insurance ($)` = round(monthly_insurance, 2),
    `Monthly PMI ($)` = round(monthly_pmi, 2),
    `Total Monthly Cost ($)` = round(monthly_total, 2)
  )

View(property_report)
# Export individual property report to Excel
addWorksheet(wb, "Individual Properties")

writeData(wb, "Individual Properties", property_report)

setColWidths(
  wb, "Individual Properties",
  cols = 1:15, widths = "auto"
)

saveWorkbook(
  wb,
  "Housing_Affordability_Report.xlsx",
  overwrite = TRUE
)