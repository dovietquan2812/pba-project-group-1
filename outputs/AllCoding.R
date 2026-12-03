# ==============================================================================
# Project: Do Delivery Delays or Higher Shipping Costs Matter More?
#          Evidence from Brazilian E-Commerce (Olist Dataset)
# ==============================================================================

# Install packages if needed:
# install.packages(c("tidyverse", "lubridate", "broom", "marginaleffects", "DescTools", "car"))

library(tidyverse)
library(lubridate)
library(broom)
library(marginaleffects)
library(DescTools)
library(car)

# ------------------------------------------------------------------------------
# 1. Load Raw Datasets (Section 3.1)
# ------------------------------------------------------------------------------
orders  <- read_csv("data/olist_orders_dataset.csv")
items   <- read_csv("data/olist_order_items_dataset.csv")
reviews <- read_csv("data/olist_order_reviews_dataset.csv")

# ------------------------------------------------------------------------------
# 2. Order-Level Aggregation & Deduplication (Section 3.2)
# ------------------------------------------------------------------------------
# Aggregate item-wise product prices and freight costs to the order level
items_agg <- items %>%
  group_by(order_id) %>%
  summarise(
    product_value = sum(price, na.rm = TRUE),
    freight_value = sum(freight_value, na.rm = TRUE),
    item_count    = n(),
    .groups = "drop"
  )

# Inspect multiple reviews per order and retain one review per order_id
cat("Initial number of review rows:", nrow(reviews), "\n")
cat("Unique order_ids in reviews:", n_distinct(reviews$order_id), "\n")

reviews_clean <- reviews %>%
  arrange(order_id, desc(review_creation_date), desc(review_answer_timestamp)) %>%
  distinct(order_id, .keep_all = TRUE) %>%
  select(order_id, review_score)

# ------------------------------------------------------------------------------
# 3. Merge Datasets & Construct Variables (Section 3.3)
# ------------------------------------------------------------------------------
df_clean <- orders %>%
  filter(order_status == "delivered") %>%
  filter(
    !is.na(order_purchase_timestamp),
    !is.na(order_delivered_customer_date),
    !is.na(order_estimated_delivery_date)
  ) %>%
  inner_join(items_agg, by = "order_id") %>%
  inner_join(reviews_clean, by = "order_id") %>%
  filter(product_value > 0) %>%
  mutate(
    # Outcome variable: 1 if 1-2 stars (negative review), 0 otherwise
    low_rating = if_else(review_score <= 2, 1L, 0L),
    
    # Convert timestamps to calendar dates
    actual_date    = as.Date(order_delivered_customer_date),
    estimated_date = as.Date(order_estimated_delivery_date),
    purchase_date  = as.Date(order_purchase_timestamp),
    
    # Delivery performance variables
    raw_delay_days = as.numeric(actual_date - estimated_date),
    late_delivery  = if_else(actual_date > estimated_date, 1L, 0L),
    delay_days     = if_else(raw_delay_days > 0, raw_delay_days, 0),
    delivery_time  = as.numeric(actual_date - purchase_date),
    
    # Shipping cost ratio
    freight_ratio  = freight_value / product_value,
    
    # Purchase month
    purchase_month = format(order_purchase_timestamp, "%Y-%m")
  ) %>%
  # Exclude records with invalid negative delivery durations (if any)
  filter(delivery_time >= 0) %>%
  mutate(
    freight_ratio_group = ntile(freight_ratio, 4) %>%
      factor(labels = c("Q1 (Lowest)", "Q2", "Q3", "Q4 (Highest)"))
  )

cat("Final analytic sample size (orders):", nrow(df_clean), "\n")

# ------------------------------------------------------------------------------
# 4. Descriptive Statistics (Section 4)
# ------------------------------------------------------------------------------
# Overall sample summary
overall_summary <- df_clean %>%
  summarise(
    total_orders         = n(),
    negative_review_rate = mean(low_rating),
    late_delivery_rate   = mean(late_delivery),
    mean_delay_if_late   = mean(delay_days[late_delivery == 1]),
    median_freight_ratio = median(freight_ratio),
    mean_freight_ratio   = mean(freight_ratio),
    p99_freight_ratio    = quantile(freight_ratio, 0.99),
    mean_delivery_time   = mean(delivery_time),
    mean_item_count      = mean(item_count)
  )
print(overall_summary)

# Descriptive check for H1: Negative review rate by delivery status
h1_desc <- df_clean %>%
  group_by(late_delivery) %>%
  summarise(
    orders               = n(),
    share                = n() / nrow(df_clean),
    negative_review_rate = mean(low_rating),
    avg_review_score     = mean(review_score),
    .groups = "drop"
  )
print(h1_desc)

# Descriptive check for H2: Negative review rate by freight ratio quartiles
h2_desc <- df_clean %>%
  group_by(freight_ratio_group) %>%
  summarise(
    orders               = n(),
    min_ratio            = min(freight_ratio),
    max_ratio            = max(freight_ratio),
    negative_review_rate = mean(low_rating),
    avg_review_score     = mean(review_score),
    .groups = "drop"
  )
print(h2_desc)

# Cross-tabulation for H3: Late delivery x Freight ratio quartiles
h3_desc <- df_clean %>%
  group_by(late_delivery, freight_ratio_group) %>%
  summarise(
    orders               = n(),
    negative_review_rate = mean(low_rating),
    .groups = "drop"
  )
print(h3_desc)

# ------------------------------------------------------------------------------
# 5. Logistic Regression & Marginal Effects (Section 4 & 5)
# ------------------------------------------------------------------------------
df_model <- df_clean %>%
  mutate(
    # Rescale freight_ratio so 1 unit = +0.10 (+10 percentage points)
    freight_ratio_10pp    = freight_ratio * 10,
    # Log-transformed freight_ratio for percentage change interpretation
    log_freight_ratio     = log(freight_ratio),
    # Control variables
    log_product_value     = log(product_value),
    purchase_month_factor = factor(purchase_month)
  )

# Model 1: Binary late_delivery and freight_ratio (in 10 percentage-point units)
m1 <- glm(
  low_rating ~ late_delivery + freight_ratio_10pp + delivery_time +
    item_count + log_product_value + purchase_month_factor,
  data = df_model,
  family = binomial(link = "logit")
)

# Model 2: Includes delay_days and log_freight_ratio
m2 <- glm(
  low_rating ~ late_delivery + delay_days + log_freight_ratio + delivery_time +
    item_count + log_product_value + purchase_month_factor,
  data = df_model,
  family = binomial(link = "logit")
)

# Extract Odds Ratios (excluding month fixed-effect dummies from display)
m1_or <- tidy(m1, conf.int = TRUE, exponentiate = TRUE) %>%
  filter(!str_starts(term, "purchase_month_factor"))
print(m1_or)

m2_or <- tidy(m2, conf.int = TRUE, exponentiate = TRUE) %>%
  filter(!str_starts(term, "purchase_month_factor"))
print(m2_or)

# Model diagnostics: Multicollinearity (VIF) and McFadden's Pseudo-R2
print(vif(m1))
cat("McFadden Pseudo-R2 (Model 1):", PseudoR2(m1, which = "McFadden"), "\n")
cat("McFadden Pseudo-R2 (Model 2):", PseudoR2(m2, which = "McFadden"), "\n")

# --- Hypothesis Testing via Predicted Probabilities & Comparisons (Section 4) ---

# H1: Predicted probability of a negative review (On-time vs. Late)
h1_pred <- avg_predictions(m1, variables = "late_delivery")
print(h1_pred)

# H1: Risk Difference and Risk Ratio ("how many times more likely")
h1_diff  <- avg_comparisons(m1, variables = "late_delivery", comparison = "difference")
h1_ratio <- avg_comparisons(m1, variables = "late_delivery", comparison = "ratio")
print(h1_diff)
print(h1_ratio)

# H2 & H3: Change in predicted probability when freight_ratio moves from Q1 (25%) to Q3 (75%)
q25 <- quantile(df_model$freight_ratio_10pp, 0.25)
q75 <- quantile(df_model$freight_ratio_10pp, 0.75)

h2_iqr_diff <- avg_comparisons(
  m1,
  variables = list(freight_ratio_10pp = c(q25, q75)),
  comparison = "difference"
)
print(h2_iqr_diff)

# H2 (Log-odds change for an x% increase in freight_ratio, e.g., x = 50%)
x_pct <- 50
beta_log_fr <- coef(m2)["log_freight_ratio"]
log_odds_change <- beta_log_fr * log(1 + x_pct / 100)
cat(sprintf(
  "For a %d%% increase in freight_ratio, log-odds change by %.4f (OR = %.4f)\n",
  x_pct, log_odds_change, exp(log_odds_change)
))

# Robustness Check: Winsorize freight_ratio at the 99th percentile
p99 <- quantile(df_model$freight_ratio_10pp, 0.99)
df_robust <- df_model %>%
  mutate(freight_ratio_10pp_w = pmin(freight_ratio_10pp, p99))

m1_robust <- glm(
  low_rating ~ late_delivery + freight_ratio_10pp_w + delivery_time +
    item_count + log_product_value + purchase_month_factor,
  data = df_robust,
  family = binomial(link = "logit")
)

tidy(m1_robust, conf.int = TRUE, exponentiate = TRUE) %>%
  filter(!str_starts(term, "purchase_month_factor")) %>%
  print()

# ------------------------------------------------------------------------------
# 6. Export Clean Data & Model Tables for Tableau / Reporting
# ------------------------------------------------------------------------------
df_export <- df_clean %>%
  select(
    order_id, review_score, low_rating, late_delivery, delay_days,
    freight_value, product_value, freight_ratio, freight_ratio_group,
    delivery_time, item_count, purchase_month, purchase_date
  )

write_csv(df_export, "olist_clean_orders.csv")
write_csv(m1_or, "regression_model1_odds_ratios.csv")
write_csv(m2_or, "regression_model2_odds_ratios.csv")