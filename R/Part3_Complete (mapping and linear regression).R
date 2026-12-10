# =====================================================================
# Part 3 (complete): Match homes to the user, compare counties, score
# homes, learn from the data with machine learning, and show it all
# with charts and a map
# Owner: Palmer
#
# One script, run top to bottom (Source button). It asks the user for:
#   - down payment ($)
#   - maximum monthly payment ($), all costs included
#   - number of bedrooms wanted
#   - desired square footage (optional: press Enter to skip)
#
# Methods used
#   - Rule-based scoring: a transparent 0-100 score for every home
#     (weights chosen by the group) and for every county
#   - MACHINE LEARNING (supervised classification), trained on the
#     listing data and tested on listings held back (an 80/20 split):
#       1. Logistic regression (main model): the probability that a
#          home with the user's wanted features fits their budget
#       2. Decision tree (comparison model): the same question, so the
#          two models can be compared on the held-back listings
#     Price is NOT used as a predictor. Affordability is calculated from
#     price, so using it would only rediscover our own formula. The
#     models use features a buyer can ask for: county, bedrooms, baths,
#     square feet and property type.
#
# For each user the script shows:
#   1. A plain-language summary
#   2. Chart: which counties fit the budget (share of listings that fit)
#   3. Chart: price range of the homes that fit, by county
#   4. How well the models predict (tested on held-back listings)
#   5. Chart: the model's chance that a home like yours fits, by county
#   6. The top counties by overall score, and a table of the 10 best homes
#   7. A heat map of New York counties
# Charts are also saved as PNG files (and key tables as CSV) in a folder.
#
# Objects left in R for the report (Part 4):
#   results, listing_scores, top_listings, best_per_county,
#   county_comparison, county_scores, price_band_table, match_summary,
#   ml_metrics, ml_county_probabilities, ml_odds
#
# Packages: dplyr and ggplot2 are required. The map also needs
#   install.packages(c("sf", "tigris"))   (needs internet the first time)
# If they are missing, the map is skipped and everything else still runs.
# The decision tree uses the rpart package that ships with R; if it is
# missing, only the logistic regression runs.
# =====================================================================

library(dplyr)
library(ggplot2)

# =====================================================================
# SETTINGS (everything the group may want to change is here)
# =====================================================================
housing_file <- "housing_2025_2026_compressed.rds"

use_example_users <- FALSE      # TRUE = skip the prompts, run 3 example users

# ---- Financial assumptions ----
interest_rate   <- 0.06         # 6% annual interest rate
loan_term_years <- 30           # 30-year fixed mortgage
# Placeholders the group still needs to confirm and cite
# (set a rate to 0 to leave that cost out of the monthly total)
insurance_rate     <- 0.005     # homeowners insurance, share of price per year
pmi_rate           <- 0.005     # PMI, share of loan per year
pmi_down_threshold <- 0.20      # PMI applies when down payment is under 20% of price
min_price          <- 50000     # drop likely non-market sales

# ---- What to compare ----
# "all", or one of: single_family, condo, townhouse, multi_family, apartment
filter_property_type <- "all"
# NULL compares every county; or e.g. c("Erie County", "Monroe County")
filter_counties <- NULL

# ---- Listing score ----
# Weights are judgment calls and must add to 1. State them in the proposal.
listing_weights <- c(headroom = 0.35,   # cushion under the user's monthly limit
                     space    = 0.30,   # square footage vs. the size wanted
                     beds     = 0.20,   # bedrooms vs. the number wanted (up to +2 extra)
                     baths    = 0.15)   # bathrooms (up to 3)
comfortable_headroom     <- 0.20   # headroom counts fully at 20% under the limit
bedroom_shortfall_factor <- 0.5    # one bedroom short: whole score x 0.5
sqft_range     <- c(200, 10000)    # square footage treated as realistic
min_ppsf_share <- 0.25             # drop homes priced under 25% of their county's
                                   #   median price per sq ft (likely non-market sales)
top_n_listings <- 10               # best homes shown per user

# ---- Machine learning ----
run_ml        <- TRUE
test_fraction <- 0.20     # share of listings held back to test the models
ml_seed       <- 345      # makes the random train/test split repeatable
desired_baths <- NULL     # NULL = median baths of the matching listings

# ---- County score ----
# Judgment-call weights; must add to 1. State them in the proposal.
county_score_weights <- c(share          = 0.40,  # share of the county's listings that fit
                          ml_probability = 0.30,  # logistic regression probability
                          headroom       = 0.20,  # how far under the limit the typical match is
                          options        = 0.10)  # number of matching homes (log scale)

# ---- Heat map ----
draw_heat_map <- TRUE
#   "county_score"         overall county score, 0-100 (uses the ML probability)
#   "pct_affordable"       share of the county's listings that fit the budget
#   "prob_typical_home"    logistic regression chance a home like yours fits
#   "median_listing_score" typical quality of the affordable homes (0-100)
#   "best_listing_score"   the best affordable home in the county (0-100)
map_metric <- "county_score"

# ---- Saving ----
save_outputs <- TRUE
output_dir   <- "model_output"

stopifnot(abs(sum(listing_weights) - 1) < 1e-9,
          abs(sum(county_score_weights) - 1) < 1e-9)

# =====================================================================
# 1. Load and prepare the property data
#    Removes rows Part 1 removes (harmless if already removed).
# =====================================================================
housing <- readRDS(housing_file) %>%
  filter(!status %in% c("other", "active"),
         !property_type %in% c("land", "manufactured", "other")) %>%
  mutate(price = last_sold_price) %>%       # price used for every property
  filter(price >= min_price)
stopifnot(nrow(housing) > 0)

counties <- sort(unique(housing$county))
counties <- counties[!is.na(counties)]
if (!is.null(filter_counties)) counties <- intersect(counties, filter_counties)

if (save_outputs) dir.create(output_dir, showWarnings = FALSE)

# =====================================================================
# 2. User inputs
# =====================================================================

# Keeps asking until the user types a valid number
ask_number <- function(prompt_text, min_value = 0) {
  repeat {
    answer <- readline(prompt_text)
    x <- suppressWarnings(as.numeric(gsub("[$, ]", "", answer)))
    if (!is.na(x) && x >= min_value) return(x)
    cat("Please enter a number of at least", min_value, "\n")
  }
}

# Same, but pressing Enter skips the question (returns NA)
ask_optional_number <- function(prompt_text, min_value = 0) {
  repeat {
    answer <- trimws(readline(prompt_text))
    if (answer == "") return(NA_real_)
    x <- suppressWarnings(as.numeric(gsub("[$, ]", "", answer)))
    if (!is.na(x) && x >= min_value) return(x)
    cat("Please enter a number of at least", min_value, "or press Enter to skip\n")
  }
}

if (interactive() && !use_example_users) {
  users <- data.frame(
    user_id             = 1,
    down_payment        = ask_number("Enter your down payment ($): ", 0),
    max_monthly_payment = ask_number("Enter your maximum monthly payment ($): ", 1),
    desired_beds        = ask_number("Enter the number of bedrooms you want: ", 0),
    desired_sqft        = ask_optional_number(
      "Enter your desired square footage (press Enter to skip): ", 100),
    stringsAsFactors = FALSE
  )
} else {
  message("Using the three example users (no prompts).")
  users <- data.frame(
    user_id             = 1:3,
    down_payment        = c(40000, 100000, 10000),
    max_monthly_payment = c(2100, 3500, 1400),
    desired_beds        = c(3, 3, 2),
    desired_sqft        = c(1800, 2500, NA),
    stringsAsFactors = FALSE
  )
}

# =====================================================================
# 3. Cost out every home and find the affordable ones
# =====================================================================

# Monthly principal + interest on a fixed-rate mortgage
monthly_payment <- function(loan, annual_rate, years) {
  r <- annual_rate / 12
  n <- years * 12
  if (r == 0) return(loan / n)
  loan * r / (1 - (1 + r)^(-n))
}

# Cost out EVERY property with the wanted number of bedrooms or one fewer
# (plus any type/county filters), in all counties, and flag the ones
# within the monthly payment.
evaluate_user <- function(u, data) {
  data <- data %>%
    filter(county %in% counties, !is.na(beds), beds >= u$desired_beds - 1)
  if (filter_property_type != "all") {
    data <- data %>% filter(property_type == filter_property_type)
  }

  data %>%
    mutate(
      user_id             = u$user_id,
      desired_beds        = u$desired_beds,
      desired_sqft        = u$desired_sqft,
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
           monthly_pmi, monthly_total, desired_beds, desired_sqft,
           max_monthly_payment, affordable)
}

all_candidates <- bind_rows(lapply(split(users, users$user_id),
                                   evaluate_user, data = housing))

# Affordable properties only, cheapest monthly cost first
results <- all_candidates %>%
  filter(affordable) %>%
  arrange(user_id, monthly_total) %>%
  select(-affordable)

# =====================================================================
# 4. County comparison (one row per county per user, all counties)
# =====================================================================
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

# Affordable homes per county and price band
price_breaks <- c(0, 100000, 200000, 300000, 400000, 500000, Inf)
price_labels <- c("Under $100k", "$100k-$200k", "$200k-$300k",
                  "$300k-$400k", "$400k-$500k", "$500k+")
price_band_table <- results %>%
  mutate(price_band = cut(price, breaks = price_breaks, labels = price_labels,
                          right = FALSE)) %>%
  count(user_id, county, price_band, name = "n_homes")

# One row per user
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

# =====================================================================
# 5. Listing-level score (0-100) for every affordable home
# =====================================================================
valid_sqft <- function(s) !is.na(s) & s >= sqft_range[1] & s <= sqft_range[2]

# Rescale to 0-1 using the 1st and 99th percentiles so a few extreme
# values do not squash everyone else (0.5 for everyone if all equal)
winsor01 <- function(x) {
  lo <- quantile(x, 0.01, na.rm = TRUE)
  hi <- quantile(x, 0.99, na.rm = TRUE)
  if (!is.finite(lo) || !is.finite(hi) || hi <= lo) return(ifelse(is.na(x), NA_real_, 0.5))
  pmin(pmax((x - lo) / (hi - lo), 0), 1)
}

# Rescale a vector to 0-1 (0.5 for everyone if all values are equal)
rescale01 <- function(x) {
  rng <- range(x, na.rm = TRUE)
  if (!is.finite(rng[1]) || diff(rng) == 0) return(ifelse(is.na(x), NA_real_, 0.5))
  (x - rng[1]) / diff(rng)
}

# Typical price per square foot in each county (all cleaned listings)
county_ppsf <- housing %>%
  filter(valid_sqft(sqft)) %>%
  group_by(county) %>%
  summarise(median_ppsf = median(price / sqft), .groups = "drop")

scored <- results %>%
  left_join(county_ppsf, by = "county") %>%
  mutate(price_per_sqft = ifelse(valid_sqft(sqft), price / sqft, NA_real_),
         plausible = is.na(price_per_sqft) |
                     price_per_sqft >= min_ppsf_share * median_ppsf)

n_removed <- sum(!scored$plausible)

listing_scores <- scored %>%
  filter(plausible) %>%
  group_by(user_id) %>%
  mutate(
    headroom_part = pmin(pmax((1 - monthly_total / max_monthly_payment) /
                              comfortable_headroom, 0), 1),
    # Square footage: full credit at or above the wanted size, proportional
    # credit below it. If no size was entered, compare homes with each other.
    space_part    = case_when(
      !valid_sqft(sqft)    ~ 0,
      !is.na(desired_sqft) ~ pmin(sqft / desired_sqft, 1),
      TRUE                 ~ winsor01(ifelse(valid_sqft(sqft), log(sqft), NA_real_))
    ),
    # Bedrooms: 0 if one short, then 1/3 at the wanted number, 2/3 with one
    # extra and full credit with two or more extra
    beds_part      = pmin(pmax(beds - desired_beds + 1, 0), 3) / 3,
    bedroom_factor = ifelse(beds < desired_beds, bedroom_shortfall_factor, 1),
    baths_part     = pmin(baths, 3) / 3,
    listing_score  = 100 * (listing_weights[["headroom"]] * headroom_part +
                            listing_weights[["space"]]    * space_part +
                            listing_weights[["beds"]]     * beds_part +
                            listing_weights[["baths"]]    * baths_part) *
                     bedroom_factor
  ) %>%
  arrange(desc(listing_score), monthly_total, .by_group = TRUE) %>%   # ties: cheaper first
  mutate(listing_rank = row_number()) %>%
  ungroup()

# Top homes per user
top_listings <- listing_scores %>%
  filter(listing_rank <= top_n_listings) %>%
  select(user_id, listing_rank, listing_score, street, unit, city, county,
         property_type, beds, desired_beds, baths, sqft, desired_sqft, price,
         loan_amount, monthly_total, max_monthly_payment)

# Best home in each county
best_per_county <- listing_scores %>%
  group_by(user_id, county) %>%
  slice_min(listing_rank, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(user_id, county, listing_rank, listing_score, street, city,
         property_type, beds, baths, sqft, price, monthly_total)

# County summaries of the scored homes (price range chart and heat map)
county_listing_stats <- listing_scores %>%
  group_by(user_id, county) %>%
  summarise(median_listing_score = median(listing_score),
            best_listing_score   = max(listing_score),
            lowest_price         = min(price),
            median_price         = median(price),
            highest_price        = max(price),
            .groups = "drop")

# =====================================================================
# 6. Machine learning: can we predict whether a home is affordable?
#    Supervised classification. For each user, every costed home is
#    labelled affordable (TRUE) or not (FALSE). The models learn from
#    80% of the homes and are tested on the 20% they have never seen.
# =====================================================================

# Area under the ROC curve: the chance the model scores a random
# affordable home higher than a random unaffordable one (0.5 = guessing)
auc <- function(actual, score) {
  n1 <- sum(actual)
  n0 <- sum(!actual)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  (sum(rank(score)[actual]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

fit_ml_models <- function(u) {
  d <- all_candidates %>%
    filter(user_id == u$user_id, !is.na(baths), valid_sqft(sqft)) %>%
    mutate(lsqft = log(sqft),
           affordable_f = factor(affordable, levels = c(FALSE, TRUE)))

  # Nothing to learn if every home (or no home) is affordable
  if (length(unique(d$affordable)) < 2) return(NULL)

  set.seed(ml_seed + u$user_id)
  in_test <- runif(nrow(d)) < test_fraction
  train   <- d[!in_test, ]

  # Model 1: logistic regression (suppressWarnings: R warns when some
  # fitted probabilities are essentially 0 or 1)
  fit <- suppressWarnings(
    glm(affordable ~ county + beds + baths + lsqft + property_type,
        data = train, family = binomial())
  )

  # Model 2: decision tree (rpart ships with R)
  tree <- NULL
  if (requireNamespace("rpart", quietly = TRUE)) {
    tree <- rpart::rpart(affordable_f ~ county + beds + baths + lsqft + property_type,
                         data = train, method = "class",
                         control = rpart::rpart.control(cp = 0.001, minbucket = 50))
  }

  # Test both on the held-back homes (only categories the model has seen)
  test <- d[in_test, ] %>%
    filter(county %in% fit$xlevels$county,
           property_type %in% fit$xlevels$property_type)
  p_logit <- predict(fit, newdata = test, type = "response")

  score_model <- function(name, p) {
    data.frame(user_id           = u$user_id,
               model             = name,
               n_train           = nrow(train),
               n_test            = nrow(test),
               share_affordable  = mean(d$affordable),
               accuracy          = mean((p > 0.5) == test$affordable),
               majority_baseline = max(mean(test$affordable), 1 - mean(test$affordable)),
               auc               = auc(test$affordable, p),
               stringsAsFactors  = FALSE)
  }
  metrics <- score_model("Logistic regression", p_logit)
  if (!is.null(tree)) {
    p_tree  <- predict(tree, newdata = test, type = "prob")[, "TRUE"]
    metrics <- bind_rows(metrics, score_model("Decision tree", p_tree))
  }

  # The home the user has in mind, evaluated in every county
  wanted_type <- if (filter_property_type != "all") filter_property_type else "single_family"
  if (!wanted_type %in% fit$xlevels$property_type) {
    wanted_type <- names(sort(table(train$property_type), decreasing = TRUE))[1]
  }
  wanted_sqft <- if (!is.na(u$desired_sqft)) u$desired_sqft else median(d$sqft)
  wanted <- data.frame(
    county        = fit$xlevels$county,
    property_type = wanted_type,
    beds          = u$desired_beds,
    baths         = if (is.null(desired_baths)) median(d$baths) else desired_baths,
    lsqft         = log(wanted_sqft),
    stringsAsFactors = FALSE
  )
  probs <- data.frame(
    user_id       = u$user_id,
    county        = wanted$county,
    prob_logistic = predict(fit, newdata = wanted, type = "response"),
    prob_tree     = if (!is.null(tree)) {
                      predict(tree, newdata = wanted, type = "prob")[, "TRUE"]
                    } else NA_real_,
    stringsAsFactors = FALSE
  )

  # What the logistic regression learned: how each feature changes the
  # ODDS that a home fits the budget (holding the other features fixed)
  odds <- data.frame(
    user_id     = u$user_id,
    per_extra_bedroom   = exp(coef(fit)[["beds"]]),
    per_extra_bathroom  = exp(coef(fit)[["baths"]]),
    when_sqft_doubles   = 2^coef(fit)[["lsqft"]]
  )

  list(metrics = metrics, probs = probs, odds = odds)
}

ml_outputs <- list()
if (run_ml) {
  ml_outputs <- Filter(Negate(is.null),
                       lapply(split(users, users$user_id), fit_ml_models))
}

ml_metrics <- if (length(ml_outputs) > 0) {
  bind_rows(lapply(ml_outputs, function(m) m$metrics))
} else {
  data.frame(user_id = numeric(0), model = character(0), n_train = numeric(0),
             n_test = numeric(0), share_affordable = numeric(0), accuracy = numeric(0),
             majority_baseline = numeric(0), auc = numeric(0))
}
ml_county_probabilities <- if (length(ml_outputs) > 0) {
  bind_rows(lapply(ml_outputs, function(m) m$probs))
} else {
  data.frame(user_id = numeric(0), county = character(0),
             prob_logistic = numeric(0), prob_tree = numeric(0))
}
ml_odds <- if (length(ml_outputs) > 0) {
  bind_rows(lapply(ml_outputs, function(m) m$odds))
} else {
  data.frame(user_id = numeric(0), per_extra_bedroom = numeric(0),
             per_extra_bathroom = numeric(0), when_sqft_doubles = numeric(0))
}

# =====================================================================
# 7. County score (0-100): combines the data and the ML probability
# =====================================================================
county_scores <- county_comparison %>%
  left_join(ml_county_probabilities %>%
              select(user_id, county, prob_typical_home = prob_logistic),
            by = c("user_id", "county")) %>%
  left_join(users %>% select(user_id, max_monthly_payment), by = "user_id") %>%
  group_by(user_id) %>%
  mutate(
    share_part    = ifelse(is.na(pct_affordable), 0, pct_affordable),
    ml_part       = ifelse(is.na(prob_typical_home), 0, prob_typical_home),
    headroom_part = ifelse(is.na(median_monthly), 0,
                           pmin(pmax(1 - median_monthly / max_monthly_payment, 0), 1)),
    options_part  = rescale01(log1p(n_affordable)),
    # If no model could be fit for this user, drop that part and rescale
    w_ml          = ifelse(all(is.na(prob_typical_home)), 0,
                           county_score_weights[["ml_probability"]]),
    county_score  = 100 * (county_score_weights[["share"]]   * share_part +
                           w_ml                              * ml_part +
                           county_score_weights[["headroom"]] * headroom_part +
                           county_score_weights[["options"]]  * options_part) /
                    (county_score_weights[["share"]] + w_ml +
                     county_score_weights[["headroom"]] + county_score_weights[["options"]])
  ) %>%
  arrange(desc(county_score), .by_group = TRUE) %>%
  mutate(score_rank = row_number()) %>%
  ungroup() %>%
  select(user_id, score_rank, county, county_score, n_listings, n_affordable,
         pct_affordable, prob_typical_home, median_price, median_monthly)

# =====================================================================
# 8. Tests (the script stops with an error if any check fails)
# =====================================================================

# Payment formula matches a known value ($300k, 6%, 30 years = $1,798.65)
stopifnot(abs(monthly_payment(300000, 0.06, 30) - 1798.65) < 0.01)

# Every returned home is within the monthly limit and within one bedroom of the wanted number
stopifnot(all(results$monthly_total <= results$max_monthly_payment),
          all(results$beds >= results$desired_beds - 1))

# Loan amounts are never negative and never exceed the price
stopifnot(all(results$loan_amount >= 0), all(results$loan_amount <= results$price))

# Monthly total equals the sum of its parts
parts <- with(results, monthly_pi + monthly_tax + monthly_hoa +
                       monthly_insurance + monthly_pmi)
stopifnot(all(abs(parts - results$monthly_total) < 0.01))

# County comparison is consistent
stopifnot(all(county_comparison$n_affordable <= county_comparison$n_listings),
          all(county_comparison$pct_affordable >= 0 &
              county_comparison$pct_affordable <= 1, na.rm = TRUE))
for (id in users$user_id) {
  stopifnot(sum(results$user_id == id) ==
            sum(county_comparison$n_affordable[county_comparison$user_id == id]))
}

# Every affordable home was either scored or removed as implausible
stopifnot(nrow(listing_scores) + n_removed == nrow(results))

# Scores stay between 0 and 100; ranks run 1, 2, 3, ... within each user
stopifnot(all(listing_scores$listing_score >= 0 & listing_scores$listing_score <= 100),
          all(county_scores$county_score >= 0 & county_scores$county_score <= 100))
for (id in unique(listing_scores$user_id)) {
  r <- listing_scores$listing_rank[listing_scores$user_id == id]
  stopifnot(all(sort(r) == seq_along(r)))
}

# A home one bedroom short can never score above 100 x the shortfall factor
short <- listing_scores$beds < listing_scores$desired_beds
stopifnot(all(listing_scores$listing_score[short] <= 100 * bedroom_shortfall_factor + 1e-9))

# Machine learning checks: probabilities are valid and the logistic
# regression beats guessing on the held-back homes
stopifnot(all(ml_county_probabilities$prob_logistic >= 0 &
              ml_county_probabilities$prob_logistic <= 1, na.rm = TRUE))
stopifnot(all(ml_metrics$auc[ml_metrics$model == "Logistic regression"] > 0.5, na.rm = TRUE))

cat("All tests passed.\n")
cat("Homes removed as implausibly cheap for their size:", n_removed,
    "of", nrow(results), "affordable matches\n")

# =====================================================================
# 9. Charts, tables and map
# =====================================================================

# Short text describing the user's inputs (used as chart subtitles)
input_summary <- function(u) {
  paste0("Down payment ", scales::dollar(u$down_payment),
         " | max monthly payment ", scales::dollar(u$max_monthly_payment),
         " | ", u$desired_beds, " bedrooms wanted",
         ifelse(is.na(u$desired_sqft), "",
                paste0(" | ", scales::comma(u$desired_sqft), " sq ft wanted")))
}

save_plot <- function(p, file_name) {
  if (save_outputs && !is.null(p)) {
    ggsave(file.path(output_dir, file_name), p, width = 9, height = 7, dpi = 200)
  }
}

# ---- Chart 1: share of each county's listings that fit the budget ----
make_county_chart <- function(id) {
  u <- users[users$user_id == id, ]
  d <- county_comparison %>%
    filter(user_id == id) %>%
    mutate(county_short = sub(" County$", "", county),
           value = ifelse(is.na(pct_affordable), 0, pct_affordable),
           label = ifelse(n_listings == 0, "no listings",
                          paste0(round(100 * value), "%  (",
                                 scales::comma(n_affordable), " homes)")))

  ggplot(d, aes(x = reorder(county_short, value), y = value, fill = value)) +
    geom_col() +
    geom_text(aes(label = label), hjust = -0.05, size = 3) +
    coord_flip() +
    scale_y_continuous(limits = c(0, 1), labels = scales::percent_format(accuracy = 1),
                       expand = expansion(mult = c(0, 0.30))) +
    scale_fill_gradient(low = "#c7e9c0", high = "#238b45", limits = c(0, 1), guide = "none") +
    labs(title    = paste("Which counties fit your budget? User", id),
         subtitle = input_summary(u),
         x = NULL, y = "Share of the county's listings that fit your budget") +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold"),
          panel.grid.major.y = element_blank())
}

# ---- Chart 2: price range of the homes that fit, by county ----
make_range_chart <- function(id) {
  u <- users[users$user_id == id, ]
  d <- county_listing_stats %>%
    filter(user_id == id) %>%
    mutate(county_short = reorder(sub(" County$", "", county), median_price))
  if (nrow(d) == 0) return(NULL)

  ggplot(d, aes(y = county_short)) +
    geom_segment(aes(x = lowest_price, xend = highest_price, yend = county_short),
                 linewidth = 2.5, color = "#74c476", lineend = "round") +
    geom_point(aes(x = median_price), size = 3, color = "#006d2c") +
    scale_x_continuous(labels = scales::dollar_format()) +
    labs(title    = paste("What do the homes that fit cost? User", id),
         subtitle = paste0(input_summary(u), "\nBar = lowest to highest price, dot = median"),
         x = "Sale price of homes that fit your budget", y = NULL) +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold"),
          panel.grid.major.y = element_blank())
}

# ---- Chart 3: the model's chance that a home like yours fits ----
make_probability_chart <- function(id) {
  u <- users[users$user_id == id, ]
  d <- ml_county_probabilities %>%
    filter(user_id == id) %>%
    mutate(county_short = sub(" County$", "", county))
  if (nrow(d) == 0) return(NULL)

  p <- ggplot(d, aes(x = reorder(county_short, prob_logistic), y = prob_logistic,
                     fill = prob_logistic)) +
    geom_col() +
    geom_text(aes(label = scales::percent(prob_logistic, accuracy = 1)),
              hjust = -0.1, size = 3) +
    coord_flip() +
    scale_y_continuous(limits = c(0, 1), labels = scales::percent_format(accuracy = 1),
                       expand = expansion(mult = c(0, 0.15))) +
    scale_fill_gradient(low = "#c7e9c0", high = "#238b45", limits = c(0, 1), guide = "none") +
    labs(title    = paste("Chance a home like yours fits your budget. User", id),
         subtitle = paste0(input_summary(u),
                           "\nLogistic regression, for a home with the bedrooms and size you want"),
         x = NULL, y = "Predicted probability that the home fits your budget") +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold"),
          panel.grid.major.y = element_blank())

  # Decision tree predictions shown as diamonds for comparison
  if (any(!is.na(d$prob_tree))) {
    p <- p + geom_point(aes(y = prob_tree), shape = 18, size = 3.5, color = "black") +
      labs(caption = "Bars = logistic regression, diamonds = decision tree")
  }
  p
}

# ---- Table of the best homes, in plain language ----
friendly_homes <- function(df) {
  data.frame(
    Rank           = df$listing_rank,
    Score          = round(df$listing_score, 1),
    Address        = trimws(paste(df$street, ifelse(is.na(df$unit), "", df$unit))),
    City           = df$city,
    County         = sub(" County$", "", df$county),
    Type           = tools::toTitleCase(gsub("_", " ", df$property_type)),
    Beds           = df$beds,
    Baths          = df$baths,
    `Sq Ft`        = scales::comma(df$sqft),
    Price          = scales::dollar(df$price),
    `Est. Monthly` = scales::dollar(df$monthly_total, accuracy = 1),
    Note           = ifelse(df$beds < df$desired_beds, "1 bedroom short", ""),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

# ---- Heat map data (skipped if sf/tigris are not installed) ----
if (draw_heat_map && !(requireNamespace("sf", quietly = TRUE) &&
                       requireNamespace("tigris", quietly = TRUE))) {
  message("Packages 'sf' and 'tigris' are not installed, so the heat map is skipped.\n",
          "Run install.packages(c(\"sf\", \"tigris\")) to turn it on.")
  draw_heat_map <- FALSE
}

metric_info <- list(
  county_score         = list(label = "County score, 0-100 (uses the machine learning probability)",
                              limits = c(0, 100), is_pct = FALSE, legend = "Score"),
  pct_affordable       = list(label = "Share of listings that fit the budget",
                              limits = c(0, 1),   is_pct = TRUE,  legend = "Share"),
  prob_typical_home    = list(label = "Chance a home like yours fits the budget (logistic regression)",
                              limits = c(0, 1),   is_pct = TRUE,  legend = "Chance"),
  median_listing_score = list(label = "Median score of affordable homes (0-100)",
                              limits = c(0, 100), is_pct = FALSE, legend = "Score"),
  best_listing_score   = list(label = "Best affordable home's score (0-100)",
                              limits = c(0, 100), is_pct = FALSE, legend = "Score")
)
stopifnot(map_metric %in% names(metric_info))

if (draw_heat_map) {
  library(sf)

  map_values <- county_scores %>%
    select(user_id, county, county_score, pct_affordable, prob_typical_home) %>%
    left_join(county_listing_stats %>%
                select(user_id, county, median_listing_score, best_listing_score),
              by = c("user_id", "county"))
  metric_data <- map_values %>%
    mutate(value = .data[[map_metric]]) %>%
    select(user_id, county, value)

  # A few listings carry a neighboring county's FIPS code, so the most
  # common code in each county is used.
  fips_lookup <- housing %>%
    count(county, county_fips, name = "listings") %>%
    group_by(county) %>%
    slice_max(listings, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    transmute(county, GEOID = sprintf("%05d", as.integer(county_fips)))

  options(tigris_use_cache = TRUE)
  ny_counties <- tigris::counties(state = "NY", cb = TRUE) %>%
    st_transform(5070)    # projected coordinates so labels sit in the right place

  # Map checks
  stopifnot(nrow(ny_counties) == 62)                          # NY has 62 counties
  stopifnot(all(fips_lookup$GEOID %in% ny_counties$GEOID))    # every county found on the map
  stopifnot(all(metric_data$value >= metric_info[[map_metric]]$limits[1] &
                metric_data$value <= metric_info[[map_metric]]$limits[2], na.rm = TRUE))
}

make_map <- function(id) {
  u    <- users[users$user_id == id, ]
  info <- metric_info[[map_metric]]
  fmt  <- if (info$is_pct) function(x) paste0(round(100 * x), "%") else
                           function(x) as.character(round(x))

  plot_data <- ny_counties %>%
    left_join(fips_lookup, by = "GEOID") %>%
    left_join(metric_data %>% filter(user_id == id), by = "county") %>%
    mutate(label_text = ifelse(is.na(value), NA_character_,
                               paste0(NAME, "\n", fmt(value))))

  ggplot(plot_data) +
    geom_sf(aes(fill = value), color = "white", linewidth = 0.3) +
    geom_sf_text(data = filter(plot_data, !is.na(value)),
                 aes(label = label_text), size = 2.4, lineheight = 0.9,
                 check_overlap = TRUE) +
    scale_fill_gradient(low = "#ffffcc", high = "#238b45",
                        limits = info$limits, na.value = "grey85",
                        name = info$legend,
                        labels = if (info$is_pct) scales::percent_format(accuracy = 1)
                                 else waiver()) +
    labs(title    = paste("Where could I afford a home? User", id),
         subtitle = paste0(input_summary(u), "\n", info$label),
         caption  = paste("Grey counties have no data: no listings in the dataset,",
                          "or no affordable homes for this measure.")) +
    theme_void() +
    theme(plot.title = element_text(face = "bold"),
          plot.margin = margin(10, 10, 10, 10))
}

# ---- Show everything, one user at a time ----
cat("\n")
for (id in users$user_id) {
  s <- match_summary[match_summary$user_id == id, ]
  cat(strrep("=", 64), "\n", sep = "")
  cat("USER", id, "\n")
  cat(input_summary(users[users$user_id == id, ]), "\n\n")

  if (s$n_matches == 0) {
    cat("No properties found within your budget.\n",
        "Try a higher monthly payment or down payment, or fewer bedrooms.\n\n", sep = "")
    next
  }

  cat(scales::comma(s$n_matches), "of", scales::comma(s$n_listings),
      "listings fit your budget, across", s$counties_with_matches, "counties.\n")
  cat("Best county by share of listings that fit:", s$best_county, "\n\n")

  p1 <- make_county_chart(id);  print(p1);  save_plot(p1, sprintf("chart_counties_user_%s.png", id))
  p2 <- make_range_chart(id);   print(p2);  save_plot(p2, sprintf("chart_price_range_user_%s.png", id))

  # Machine learning results
  if (run_ml && id %in% ml_metrics$user_id) {
    cat("Machine learning: can we predict which homes fit your budget?\n")
    cat("Models were trained on most listings and tested on listings they had not seen.\n")
    print(as.data.frame(
      ml_metrics %>%
        filter(user_id == id) %>%
        transmute(Model = model,
                  `Test accuracy`       = scales::percent(accuracy, accuracy = 0.1),
                  `Guessing baseline`   = scales::percent(majority_baseline, accuracy = 0.1),
                  `AUC (0.5 = guessing)` = round(auc, 3))
    ), row.names = FALSE)
    o <- ml_odds[ml_odds$user_id == id, ]
    cat(sprintf(paste0("What the logistic regression learned (other features held fixed): ",
                       "the odds that a home fits your budget are multiplied by %.2f for each ",
                       "extra bedroom, %.2f for each extra bathroom, and %.2f when square ",
                       "footage doubles.\n\n"),
                o$per_extra_bedroom, o$per_extra_bathroom, o$when_sqft_doubles))

    p3 <- make_probability_chart(id)
    if (!is.null(p3)) { print(p3); save_plot(p3, sprintf("chart_ml_probability_user_%s.png", id)) }
  }

  cat("Top counties by overall score (0-100):\n")
  print(as.data.frame(
    county_scores %>%
      filter(user_id == id, score_rank <= 5) %>%
      transmute(Rank = score_rank,
                County = sub(" County$", "", county),
                Score = round(county_score, 1),
                `Listings that fit` = scales::comma(n_affordable),
                `Share that fit` = scales::percent(pct_affordable, accuracy = 1),
                `Chance (ML)` = scales::percent(prob_typical_home, accuracy = 1))
  ), row.names = FALSE)
  cat("\n")

  cat("Your", top_n_listings, "best homes (listing score 0-100):\n")
  print(friendly_homes(top_listings %>% filter(user_id == id)), row.names = FALSE)
  cat("\n")

  if (draw_heat_map) {
    p4 <- make_map(id);  print(p4);  save_plot(p4, sprintf("map_user_%s.png", id))
  }
}

if (save_outputs) {
  write.csv(county_scores,  file.path(output_dir, "county_scores.csv"),  row.names = FALSE)
  write.csv(top_listings,   file.path(output_dir, "top_listings.csv"),   row.names = FALSE)
  write.csv(ml_metrics,     file.path(output_dir, "ml_metrics.csv"),     row.names = FALSE)
  cat("Charts and tables saved in the folder:", normalizePath(output_dir), "\n")
}
