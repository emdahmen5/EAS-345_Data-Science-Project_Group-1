# =====================================================================
# Part 3 of the Model: Match properties to user constraints
#   - The user enters a down payment and a maximum monthly payment
#   - Find matching properties
#   - Estimate the loan amount needed for each property
#   - Estimate the monthly cost for each property
#   - Test and return results
# Owner: Palmer
# Input : housing_2025_2026_compressed.rds (combined dataset)
# Output: `results` (one row per matching property per user)
#         `match_summary` (one row per user, including users with 0 matches)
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
# 3. User inputs
#    The user is asked for a down payment and a maximum monthly payment
#    (the most they can pay per month for the home, all costs included).
#    County, property type and bedrooms come from the filters below.
#    Set use_example_users <- TRUE to skip the prompts and run the
#    three example users instead (used for testing).
# ---------------------------------------------------------------------
use_example_users <- FALSE

filter_county        <- "Erie County"
filter_property_type <- "single_family"
filter_min_beds      <- 3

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
    down_payment        = ask_number("Enter your down payment [$]: ", 0),
    max_monthly_payment = ask_number("Enter your maximum monthly payment [$]: ", 1),
    county              = filter_county,
    property_type       = filter_property_type,
    min_beds            = filter_min_beds,
    stringsAsFactors = FALSE
  )
} else {
  message("Using the three example users (no prompts).")
  users <- data.frame(
    user_id             = 1:3,
    down_payment        = c(40000, 100000, 10000),
    max_monthly_payment = c(2100, 3500, 1400),
    county              = c("Erie County", "Monroe County", "New York County"),
    property_type       = c("single_family", "single_family", "single_family"),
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

# All affordable matching properties for ONE user (a one-row data frame)
find_matches <- function(u, data) {
  data %>%
    filter(county == u$county,
           property_type == u$property_type,
           !is.na(beds), beds >= u$min_beds) %>%
    mutate(
      user_id             = u$user_id,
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
                            monthly_insurance + monthly_pmi
    ) %>%
    filter(monthly_total <= max_monthly_payment) %>%
    arrange(monthly_total) %>%
    select(user_id, id, street, unit, city, county, property_type,
           beds, baths, sqft, price, down_payment, loan_amount,
           monthly_pi, monthly_tax, monthly_hoa, monthly_insurance,
           monthly_pmi, monthly_total, max_monthly_payment)
}

# ---------------------------------------------------------------------
# 5. Run for every user
# ---------------------------------------------------------------------
stopifnot(exists("housing"), nrow(housing) > 0)   # fails here if sections 0-2 were skipped

results <- bind_rows(lapply(split(users, users$user_id),
                            find_matches, data = housing))

# One row per user, including users with no matches
match_summary <- users %>%
  left_join(
    results %>%
      group_by(user_id) %>%
      summarise(n_matches    = n(),
                lowest_cost  = min(monthly_total),
                median_cost  = median(monthly_total),
                highest_cost = max(monthly_total)),
    by = "user_id"
  ) %>%
  mutate(n_matches = ifelse(is.na(n_matches), 0L, n_matches))

# ---------------------------------------------------------------------
# 6. Tests (the script stops with an error if any check fails)
# ---------------------------------------------------------------------

# Test 1: payment formula matches a known value ($300k, 6%, 30 years = $1,798.65)
stopifnot(abs(monthly_payment(300000, 0.06, 30) - 1798.65) < 0.01)

# Test 2: every returned property is within its user's maximum monthly payment
stopifnot(all(results$monthly_total <= results$max_monthly_payment))

# Test 3: loan amounts are never negative and never exceed the price
stopifnot(all(results$loan_amount >= 0), all(results$loan_amount <= results$price))

# Test 4: monthly total equals the sum of its parts
parts <- with(results, monthly_pi + monthly_tax + monthly_hoa +
                       monthly_insurance + monthly_pmi)
stopifnot(all(abs(parts - results$monthly_total) < 0.01))

cat("All Part 3 tests passed.\n\n")

# ---------------------------------------------------------------------
# 7. Print output for validation
# ---------------------------------------------------------------------
print(match_summary)
print(head(results, 10))
