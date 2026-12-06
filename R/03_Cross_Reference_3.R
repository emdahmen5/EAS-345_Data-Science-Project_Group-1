# =====================================================================
# Part 3 of the Model: Match properties to user constraints
#   The user enters a down payment, a maximum monthly payment and a
#   minimum number of bedrooms. The model then:
#     - finds every matching property in every county
#     - estimates the loan amount and monthly cost of each property
#     - compares counties: how many listings fit, what share of each
#       county's listings fit, and the price range of the ones that fit
#     - tests and returns the results
# Owner: Palmer
# Input : housing_2025_2026_compressed.rds (combined dataset)
# Output: results            one row per affordable property per user
#         county_comparison  one row per county per user (all counties,
#                            including counties with 0 matches)
#         price_band_table   affordable homes per county and price band
#         match_summary      one row per user
# =====================================================================

library(dplyr)

# ---------------------------------------------------------------------
# 0. Load the combined dataset
# ---------------------------------------------------------------------
housing <- readRDS("housing_2025_2026_compressed.rds")

# ---------------------------------------------------------------------
# 1. Assumptions
# ---------------------------------------------------------------------
interest_rate   <- 0.06   # 6% annual interest rate
loan_term_years <- 30     # 30-year fixed mortgage

# Placeholders the group still needs to confirm and cite.
# Set a rate to 0 to leave that cost out of the monthly total.
insurance_rate     <- 0.005  # homeowners insurance, share of price per year
pmi_rate           <- 0.005  # PMI, share of loan per year
pmi_down_threshold <- 0.20   # PMI applies when down payment is under 20% of price
min_price          <- 50000  # drop likely non-market sales

# Price bands used to compare house price ranges across counties
price_breaks <- c(0, 100000, 200000, 300000, 400000, 500000, Inf)
price_labels <- c("Under $100k", "$100k-$200k", "$200k-$300k",
                  "$300k-$400k", "$400k-$500k", "$500k+")

# ---------------------------------------------------------------------
# 2. Prepare the property data
#    The combined RDS still contained the rows Part 1 removes, so the
#    same filters are applied here. They do nothing if already applied.
# ---------------------------------------------------------------------
housing <- housing %>%
  filter(!status %in% c("other", "active"),
         !property_type %in% c("land", "manufactured", "other")) %>%
  mutate(price = last_sold_price) %>%      # price used for every property
  filter(price >= min_price)

# ---------------------------------------------------------------------
# 3. User inputs and comparison settings
#    The user is asked for three things:
#      - down payment ($)
#      - maximum monthly payment ($), all costs included
#      - minimum number of bedrooms
#    Set use_example_users <- TRUE to skip the prompts and run the
#    three example users instead (used for testing).
# ---------------------------------------------------------------------
use_example_users <- FALSE

# "all", or one of: single_family, condo, townhouse, multi_family, apartment
filter_property_type <- "all"

# NULL compares every county; or list some, e.g. c("Erie County", "Monroe County")
filter_counties <- NULL

counties <- sort(unique(housing$county))
counties <- counties[!is.na(counties)]
if (!is.null(filter_counties)) counties <- intersect(counties, filter_counties)

# Keeps asking until the user types a valid number
ask_number <- function(prompt_text, min_value = 0) {
  repeat {
    answer <- readline(prompt_text)
    x <- suppressWarnings(as.numeric(gsub("[$, ]", "", answer)))
    if (!is.na(x) && x >= min_value) return(x)
    cat("Please enter a number of at least", min_value, "\n")
  }
}

if (interactive() && !use_example_users) {
  users <- data.frame(
    user_id             = 1,
    down_payment        = ask_number("Enter your down payment ($): ", 0),
    max_monthly_payment = ask_number("Enter your maximum monthly payment ($): ", 1),
    min_beds            = ask_number("Enter the minimum number of bedrooms: ", 0),
    stringsAsFactors = FALSE
  )
} else {
  message("Using the three example users (no prompts).")
  users <- data.frame(
    user_id             = 1:3,
    down_payment        = c(40000, 100000, 10000),
    max_monthly_payment = c(2100, 3500, 1400),
    min_beds            = c(3, 3, 2),
    stringsAsFactors = FALSE
  )
}

# ---------------------------------------------------------------------
# 4. Helper functions
# ---------------------------------------------------------------------

# Monthly principal + interest on a fixed-rate mortgage
monthly_payment <- function(loan, annual_rate, years) {
  r <- annual_rate / 12
  n <- years * 12
  if (r == 0) return(loan / n)
  loan * r / (1 - (1 + r)^(-n))
}

# Cost out EVERY property that meets the user's bedroom (and type/county)
# filters, in all counties, and flag the ones within the monthly payment.
evaluate_user <- function(u, data) {
  data <- data %>%
    filter(county %in% counties, !is.na(beds), beds >= u$min_beds)
  if (filter_property_type != "all") {
    data <- data %>% filter(property_type == filter_property_type)
  }

  data %>%
    mutate(
      user_id             = u$user_id,
      min_beds            = u$min_beds,
      max_monthly_payment = u$max_monthly_payment,
      down_payment        = u$down_payment,
      loan_amount         = pmax(price - u$down_payment, 0),
      monthly_pi          = monthly_payment(loan_amount, interest_rate, loan_term_years),
      monthly_tax         = est_monthly_tax,
      monthly_hoa         = est_monthly_hoa,
      monthly_insurance   = price * insurance_rate / 12,
      monthly_pmi         = ifelse(u$down_payment / price < pmi_down_threshold,
                                   loan_amount * pmi_rate / 12, 0),
      monthly_total       = monthly_pi + monthly_tax + monthly_hoa +
                            monthly_insurance + monthly_pmi,
      affordable          = monthly_total <= max_monthly_payment
    ) %>%
    select(user_id, id, street, unit, city, county, property_type,
           beds, baths, sqft, price, down_payment, loan_amount,
           monthly_pi, monthly_tax, monthly_hoa, monthly_insurance,
           monthly_pmi, monthly_total, min_beds, max_monthly_payment,
           affordable)
}

# ---------------------------------------------------------------------
# 5. Run for every user
# ---------------------------------------------------------------------
stopifnot(exists("housing"), nrow(housing) > 0)   # fails here if sections 0-2 were skipped

all_candidates <- bind_rows(lapply(split(users, users$user_id),
                                   evaluate_user, data = housing))

# Affordable properties only, cheapest monthly cost first
results <- all_candidates %>%
  filter(affordable) %>%
  arrange(user_id, monthly_total) %>%
  select(-affordable)

# ---- County comparison (one row per county per user) ----------------
listing_stats <- all_candidates %>%
  group_by(user_id, county) %>%
  summarise(n_listings   = n(),
            n_affordable = sum(affordable),
            .groups = "drop")

afford_stats <- results %>%
  group_by(user_id, county) %>%
  summarise(lowest_price    = min(price),
            median_price    = median(price),
            highest_price   = max(price),
            lowest_monthly  = min(monthly_total),
            median_monthly  = median(monthly_total),
            highest_monthly = max(monthly_total),
            .groups = "drop")

county_comparison <- expand.grid(user_id = users$user_id, county = counties,
                                 stringsAsFactors = FALSE) %>%
  left_join(listing_stats, by = c("user_id", "county")) %>%
  left_join(afford_stats,  by = c("user_id", "county")) %>%
  mutate(n_listings   = ifelse(is.na(n_listings), 0L, n_listings),
         n_affordable = ifelse(is.na(n_affordable), 0L, n_affordable),
         # share of the county's listings that fit the user's budget
         pct_affordable = ifelse(n_listings > 0, n_affordable / n_listings, NA_real_)) %>%
  group_by(user_id) %>%
  mutate(# share of ALL the user's matches that are in this county
         pct_of_all_matches = ifelse(sum(n_affordable) > 0,
                                     n_affordable / sum(n_affordable), NA_real_)) %>%
  arrange(desc(pct_affordable), desc(n_affordable), .by_group = TRUE) %>%
  mutate(county_rank = row_number()) %>%
  ungroup()

# ---- Affordable homes per county and price band ---------------------
price_band_table <- results %>%
  mutate(price_band = cut(price, breaks = price_breaks, labels = price_labels,
                          right = FALSE)) %>%
  count(user_id, county, price_band, name = "n_homes")

# ---- One row per user ------------------------------------------------
match_summary <- users %>%
  left_join(
    county_comparison %>%
      group_by(user_id) %>%
      summarise(n_listings            = sum(n_listings),
                n_matches             = sum(n_affordable),
                pct_affordable        = n_matches / n_listings,
                counties_with_matches = sum(n_affordable > 0),
                best_county           = ifelse(sum(n_affordable) > 0,
                                               county[1], NA_character_)),
    by = "user_id"
  )

# ---------------------------------------------------------------------
# 6. Tests (the script stops with an error if any check fails)
# ---------------------------------------------------------------------

# Test 1: payment formula matches a known value ($300k, 6%, 30 years = $1,798.65)
stopifnot(abs(monthly_payment(300000, 0.06, 30) - 1798.65) < 0.01)

# Test 2: every returned property is within its user's maximum monthly payment
stopifnot(all(results$monthly_total <= results$max_monthly_payment))

# Test 3: every returned property has enough bedrooms
stopifnot(all(results$beds >= results$min_beds))

# Test 4: loan amounts are never negative and never exceed the price
stopifnot(all(results$loan_amount >= 0), all(results$loan_amount <= results$price))

# Test 5: monthly total equals the sum of its parts
parts <- with(results, monthly_pi + monthly_tax + monthly_hoa +
                       monthly_insurance + monthly_pmi)
stopifnot(all(abs(parts - results$monthly_total) < 0.01))

# Test 6: county comparison is consistent
stopifnot(all(county_comparison$n_affordable <= county_comparison$n_listings),
          all(county_comparison$pct_affordable >= 0 &
              county_comparison$pct_affordable <= 1, na.rm = TRUE))
for (id in users$user_id) {
  stopifnot(sum(results$user_id == id) ==
            sum(county_comparison$n_affordable[county_comparison$user_id == id]))
}

cat("All Part 3 tests passed.\n\n")

# ---------------------------------------------------------------------
# 7. Print output for validation
# ---------------------------------------------------------------------
print(as.data.frame(match_summary), row.names = FALSE)

for (id in users$user_id) {
  cat("\n=== User", id, ": counties ranked by share of listings that fit ===\n")
  print(as.data.frame(
    county_comparison %>%
      filter(user_id == id) %>%
      transmute(rank = county_rank, county, n_listings, n_affordable,
                pct_affordable = round(100 * pct_affordable, 1),
                lowest_price, median_price, highest_price,
                median_monthly = round(median_monthly))
  ), row.names = FALSE)

  cat("\nUser", id, ": affordable homes by county and price band\n")
  r <- results[results$user_id == id, ]
  print(table(r$county, cut(r$price, price_breaks, price_labels, right = FALSE)))
}

print(head(results, 10))
