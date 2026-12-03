# ==============================================================================
# Project: Do Delivery Delays or Higher Shipping Costs Matter More?
#          Evidence from Brazilian E-Commerce (Olist)
# ==============================================================================

library(tidyverse)
library(lubridate)

# ------------------------------------------------------------------------------
# 1. Load Data
# ------------------------------------------------------------------------------
# Make sure these 3 CSV files are in your working directory
orders  <- read_csv("data/raw/olist_orders_dataset.csv")
items   <- read_csv("data/raw/olist_order_items_dataset.csv")
reviews <- read_csv("data/raw/olist_order_reviews_dataset.csv")

# ------------------------------------------------------------------------------
# 2. Clean & Aggregate Data to Order Level
# ------------------------------------------------------------------------------
# Aggregate item price, freight cost, and item count for each order
items_order <- items |> 
  group_by(order_id) |> 
  summarise(
    product_value = sum(price, na.rm = TRUE),
    freight_value = sum(freight_value, na.rm = TRUE),
    item_count    = n(),
    .groups = "drop"
  )

# Keep only 1 review per order (the most recent review)
reviews_order <- reviews |> 
  arrange(order_id, desc(review_creation_date)) |> 
  distinct(order_id, .keep_all = TRUE) |> 
  select(order_id, review_score)

# Merge tables and create variables from Proposal Section 3.3
df_clean <- orders |> 
  filter(order_status == "delivered") |> 
  filter(
    !is.na(order_purchase_timestamp),
    !is.na(order_delivered_customer_date),
    !is.na(order_estimated_delivery_date)
  ) |> 
  inner_join(items_order, by = "order_id") |> 
  inner_join(reviews_order, by = "order_id") |> 
  filter(product_value > 0) |> 
  mutate(
    # Outcome variable: 1 = negative review (1-2 stars), 0 = positive (3-5 stars)
    low_rating = ifelse(review_score <= 2, 1, 0),
    
    # Delivery dates and delay variables
    actual_date    = as.Date(order_delivered_customer_date),
    estimated_date = as.Date(order_estimated_delivery_date),
    purchase_date  = as.Date(order_purchase_timestamp),
    
    late_delivery = ifelse(actual_date > estimated_date, 1, 0),
    delay_days    = ifelse(actual_date > estimated_date,
                           as.numeric(actual_date - estimated_date), 0),
    delivery_time = as.numeric(actual_date - purchase_date),
    
    # Shipping cost ratio
    freight_ratio       = freight_value / product_value,
    freight_ratio_10pct = freight_ratio * 10, # 1 unit = +10 percentage points
    
    # Purchase month
    purchase_month = format(order_purchase_timestamp, "%Y-%m")
  ) |> 
  filter(delivery_time >= 0) |> 
  mutate(
    # Split freight_ratio into 4 equal-sized groups (quartiles) for comparison
    freight_group = ntile(freight_ratio, 4) |> 
      factor(labels = c("Q1 (Lowest)", "Q2", "Q3", "Q4 (Highest)"))
  )

cat("Total orders in final sample:", nrow(df_clean), "\n")

# ------------------------------------------------------------------------------
# 3. Descriptive Statistics (Compare Negative Review Rates)
# ------------------------------------------------------------------------------
# Overall averages
df_clean |> 
  summarise(
    total_orders         = n(),
    negative_review_rate = mean(low_rating),
    late_delivery_rate   = mean(late_delivery),
    median_freight_ratio = median(freight_ratio)
  )

# H1: Negative review rate by Delivery Status (0 = On-time, 1 = Late)
df_clean |> 
  group_by(late_delivery) |> 
  summarise(
    orders               = n(),
    negative_review_rate = mean(low_rating),
    avg_score            = mean(review_score)
  )

# H2: Negative review rate by Freight Ratio Quartiles
df_clean |> 
  group_by(freight_group) |> 
  summarise(
    orders               = n(),
    avg_freight_ratio    = mean(freight_ratio),
    negative_review_rate = mean(low_rating)
  )

# H3: Combined table (Late Delivery x Freight Group)
df_clean |> 
  group_by(late_delivery, freight_group) |> 
  summarise(
    orders               = n(),
    negative_review_rate = mean(low_rating),
    .groups = "drop"
  )

# ------------------------------------------------------------------------------
# 4. Logistic Regression Model
# ------------------------------------------------------------------------------
# Fit logistic regression controlling for delivery time, item count, price, and month
model <- glm(
  low_rating ~ late_delivery + freight_ratio_10pct + delivery_time +
    item_count + product_value + factor(purchase_month),
  data = df_clean,
  family = binomial
)

# Show coefficients, p-values, and Odds Ratios for the main variables (first 6 rows)
results_table <- data.frame(
  Estimate   = coef(model)[1:6],
  Odds_Ratio = exp(coef(model)[1:6]),
  P_Value    = summary(model)$coefficients[1:6, 4]
)
print(round(results_table, 4))

# ------------------------------------------------------------------------------
# 5. Compare Predicted Probabilities (for H1, H2, and H3)
# ------------------------------------------------------------------------------
# Hold control variables at typical values (median / most common month)
top_month <- names(sort(table(df_clean$purchase_month), decreasing = TRUE))[1]
q25_fr    <- quantile(df_clean$freight_ratio_10pct, 0.25)
q75_fr    <- quantile(df_clean$freight_ratio_10pct, 0.75)

# Create 4 simple scenarios to compare the likelihood of a negative review
scenarios <- data.frame(
  Scenario = c(
    "H1: On-Time (median freight)",
    "H1: Late Delivery (median freight)",
    "H2: On-Time + Low Freight (Q1)",
    "H2: On-Time + High Freight (Q3)"
  ),
  late_delivery       = c(0, 1, 0, 0),
  freight_ratio_10pct = c(
    median(df_clean$freight_ratio_10pct),
    median(df_clean$freight_ratio_10pct),
    q25_fr,
    q75_fr
  ),
  delivery_time  = median(df_clean$delivery_time),
  item_count     = 1,
  product_value  = median(df_clean$product_value),
  purchase_month = top_month
)

# Predict probability of getting a negative review (1-2 stars)
scenarios$Predicted_Prob <- predict(model, newdata = scenarios, type = "response")
print(scenarios |>  select(Scenario, Predicted_Prob))

# ------------------------------------------------------------------------------
# 6. Export Clean Dataset for Tableau
# ------------------------------------------------------------------------------
df_export <- df_clean |> 
  select(
    order_id, review_score, low_rating, late_delivery, delay_days,
    freight_value, product_value, freight_ratio, freight_group,
    delivery_time, item_count, purchase_month, purchase_date
  )

write_csv(df_export, "olist_clean_orders.csv")
cat("Saved olist_clean_orders.csv successfully! Ready for Tableau.\n")
