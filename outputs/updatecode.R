library(tidyverse)
library(lubridate)
library(sandwich)
library(lmtest)
library(car)

orders    <- read_csv("data/raw/olist_orders_dataset.csv")
items     <- read_csv("data/raw/olist_order_items_dataset.csv")
reviews   <- read_csv("data/raw/olist_order_reviews_dataset.csv")
customers <- read_csv("data/raw/olist_customers_dataset.csv")
products  <- read_csv("data/raw/olist_products_dataset.csv")


items_order <- items |>
  left_join(select(products, product_id, product_category_name), by = "product_id") |>
  arrange(order_id, desc(price)) |>
  group_by(order_id) |>
  summarise(
    product_value  = sum(price, na.rm = TRUE),
    freight_value  = sum(freight_value, na.rm = TRUE),
    item_count     = n(),
    primary_seller = first(seller_id),
    category       = first(product_category_name),
    .groups = "drop"
  )

# Keep top 15 product categories and group smaller ones into "other"
top_15_cats <- names(sort(table(items_order$category), decreasing = TRUE))[1:15]
items_order <- items_order |>
  mutate(
    category = replace_na(category, "unknown"),
    category = ifelse(category %in% top_15_cats, category, "other")
  )

# Keep only the most recent review per order
reviews_order <- reviews |>
  arrange(order_id, desc(review_creation_date)) |>
  distinct(order_id, .keep_all = TRUE) |>
  select(order_id, review_score)

# Merge all tables and create variables
df_clean <- orders |>
  filter(order_status == "delivered") |>
  filter(
    !is.na(order_purchase_timestamp),
    !is.na(order_delivered_customer_date),
    !is.na(order_estimated_delivery_date)
  ) |>
  inner_join(items_order, by = "order_id") |>
  inner_join(reviews_order, by = "order_id") |>
  left_join(select(customers, customer_id, customer_state), by = "customer_id") |>
  filter(product_value > 0) |>
  mutate(
    low_rating     = ifelse(review_score <= 2, 1, 0),
    only_1star     = ifelse(review_score == 1, 1, 0),
    
    actual_date    = as.Date(order_delivered_customer_date),
    estimated_date = as.Date(order_estimated_delivery_date),
    purchase_date  = as.Date(order_purchase_timestamp),
    
    late_delivery      = ifelse(actual_date > estimated_date, 1, 0),
    delay_days         = ifelse(actual_date > estimated_date,
                                as.numeric(actual_date - estimated_date), 0),
    delivery_time      = as.numeric(actual_date - purchase_date),
    promised_lead_time = as.numeric(estimated_date - purchase_date),
    
    # Group delay_days into 5 simple brackets
    delay_bracket = cut(
      delay_days,
      breaks = c(-1, 0, 3, 7, 14, Inf),
      labels = c("On-Time", "1-3 Days", "4-7 Days", "8-14 Days", "15+ Days")
    ),
    
    freight_ratio       = freight_value / product_value,
    freight_ratio_10pct = freight_ratio * 10,     # 1 unit = +10 percentage points
    product_value_100   = product_value / 100,    # 1 unit = +100 BRL
    purchase_month      = format(order_purchase_timestamp, "%Y-%m")
  ) |>
  # Keep clean 2017-2018 period (removes sparse 2016 test months that broke Intercept)
  filter(
    delivery_time >= 0,
    promised_lead_time >= 0,
    purchase_date >= as.Date("2017-01-01"),
    purchase_date <= as.Date("2018-08-31")
  ) |>
  mutate(
    freight_group = ntile(freight_ratio, 4) |>
      factor(labels = c("Q1 (Lowest)", "Q2", "Q3", "Q4 (Highest)"))
  )

cat("Final Sample Size (N):", nrow(df_clean), "\n")


df_clean |>
  summarise(
    total_orders         = n(),
    negative_review_rate = mean(low_rating),
    late_delivery_rate   = mean(late_delivery),
    median_freight_ratio = median(freight_ratio),
    median_promised_days = median(promised_lead_time)
  ) |>
  print()

cor_matrix <- df_clean |>
  select(low_rating, late_delivery, delay_days, freight_ratio,
         promised_lead_time, delivery_time, item_count, product_value_100) |>
  cor() |>
  round(3)
print(cor_matrix)


m1 <- glm(
  low_rating ~ late_delivery + freight_ratio_10pct + promised_lead_time +
    item_count + product_value_100 + factor(customer_state) +
    factor(category) + factor(purchase_month),
  data = df_clean,
  family = binomial
)

m2 <- glm(
  low_rating ~ delay_bracket + freight_ratio_10pct + promised_lead_time +
    item_count + product_value_100 + factor(customer_state) +
    factor(category) + factor(purchase_month),
  data = df_clean,
  family = binomial
)

# Seller-clustered Standard Errors (accounts for orders from the same seller)
ct_m1 <- coeftest(m1, vcov = vcovCL(m1, cluster = df_clean$primary_seller))
ct_m2 <- coeftest(m2, vcov = vcovCL(m2, cluster = df_clean$primary_seller))

# Print Model 1 results (first 6 rows: main variables)
m1_table <- data.frame(
  Beta       = round(ct_m1[1:6, 1], 4),
  Cluster_SE = round(ct_m1[1:6, 2], 4),
  OR         = round(exp(ct_m1[1:6, 1]), 4),
  OR_95_Low  = round(exp(ct_m1[1:6, 1] - 1.96 * ct_m1[1:6, 2]), 4),
  OR_95_High = round(exp(ct_m1[1:6, 1] + 1.96 * ct_m1[1:6, 2]), 4),
  P_Value    = round(ct_m1[1:6, 4], 4)
)
cat("\n--- MODEL 1 (Baseline Logit with Seller-Clustered SEs) ---\n")
print(m1_table)

# Print Model 2 results (first 9 rows: main variables + 4 delay brackets)
m2_table <- data.frame(
  Beta       = round(ct_m2[1:9, 1], 4),
  Cluster_SE = round(ct_m2[1:9, 2], 4),
  OR         = round(exp(ct_m2[1:9, 1]), 4),
  OR_95_Low  = round(exp(ct_m2[1:9, 1] - 1.96 * ct_m2[1:9, 2]), 4),
  OR_95_High = round(exp(ct_m2[1:9, 1] + 1.96 * ct_m2[1:9, 2]), 4),
  P_Value    = round(ct_m2[1:9, 4], 4)
)
cat("\n--- MODEL 2 (Delay Brackets with Seller-Clustered SEs) ---\n")
print(m2_table)

# Model Fit (McFadden Pseudo-R2, AIC) & Likelihood Ratio Test (Model 1 vs Model 2)
cat("\nModel 1 -> Pseudo-R2:", round(1 - (m1$deviance / m1$null.deviance), 4),
    "| AIC:", round(AIC(m1), 1), "\n")
cat("Model 2 -> Pseudo-R2:", round(1 - (m2$deviance / m2$null.deviance), 4),
    "| AIC:", round(AIC(m2), 1), "\n")

cat("\n--- Likelihood Ratio Test (Model 1 vs Model 2) ---\n")
anova(m1, m2, test = "Chisq") |> print()

# Multicollinearity Check (VIF)
cat("\n--- VIF (Model 1 & Model 2) ---\n")
vif(m1) |> round(3) |> print()
vif(m2) |> round(3) |> print()


# H1: What if every order in our sample were On-Time vs. Late?
p_ontime <- df_clean |>
  mutate(late_delivery = 0) |>
  predict(m1, newdata = _, type = "response") |>
  mean()

p_late <- df_clean |>
  mutate(late_delivery = 1) |>
  predict(m1, newdata = _, type = "response") |>
  mean()

# H2: What if every order had Q1 (25%) vs. Q3 (75%) freight_ratio?
q25 <- quantile(df_clean$freight_ratio_10pct, 0.25)
q75 <- quantile(df_clean$freight_ratio_10pct, 0.75)

p_q1 <- df_clean |>
  mutate(freight_ratio_10pct = q25) |>
  predict(m1, newdata = _, type = "response") |>
  mean()

p_q3 <- df_clean |>
  mutate(freight_ratio_10pct = q75) |>
  predict(m1, newdata = _, type = "response") |>
  mean()

prob_summary <- data.frame(
  Comparison = c("H1: On-Time", "H1: Late Delivery", "H2: Low Freight (Q1)", "H2: High Freight (Q3)"),
  Avg_Predicted_Prob = round(c(p_ontime, p_late, p_q1, p_q3), 4)
)
cat("\n--- Average Predicted Probabilities (Full Sample) ---\n")
print(prob_summary)


# R1: Winsorize extreme freight_ratio outliers at 99th percentile
p99 <- quantile(df_clean$freight_ratio_10pct, 0.99)
df_clean <- df_clean |> mutate(freight_ratio_w = pmin(freight_ratio_10pct, p99))

r1_wins <- glm(
  low_rating ~ late_delivery + freight_ratio_w + promised_lead_time +
    item_count + product_value_100 + factor(customer_state) +
    factor(category) + factor(purchase_month),
  data = df_clean, family = binomial
)
ct_r1 <- coeftest(r1_wins, vcov = vcovCL(r1_wins, cluster = df_clean$primary_seller))
cat("\n--- ROBUSTNESS 1: Winsorized 99% Freight Ratio (Beta, SE, z, p) ---\n")
print(round(ct_r1[1:6, ], 4))

# R2: Stricter outcome (1-Star reviews only)
r2_1star <- glm(
  only_1star ~ late_delivery + freight_ratio_10pct + promised_lead_time +
    item_count + product_value_100 + factor(customer_state) +
    factor(category) + factor(purchase_month),
  data = df_clean, family = binomial
)
ct_r2 <- coeftest(r2_1star, vcov = vcovCL(r2_1star, cluster = df_clean$primary_seller))
cat("\n--- ROBUSTNESS 2: 1-Star Only Logit (Beta, SE, z, p) ---\n")
print(round(ct_r2[1:6, ], 4))

# R3: Linear Probability Model (OLS with Seller-Clustered SEs -> direct % point effects + SE!)
r3_lpm <- lm(
  low_rating ~ late_delivery + freight_ratio_10pct + promised_lead_time +
    item_count + product_value_100 + factor(customer_state) +
    factor(category) + factor(purchase_month),
  data = df_clean
)
ct_r3 <- coeftest(r3_lpm, vcov = vcovCL(r3_lpm, cluster = df_clean$primary_seller))
cat("\n--- ROBUSTNESS 3: Linear Probability Model (OLS) ---\n")
print(round(ct_r3[1:6, ], 4))


df_clean |>
  select(
    order_id, review_score, low_rating, late_delivery, delay_days, delay_bracket,
    freight_value, product_value, freight_ratio, freight_group,
    delivery_time, promised_lead_time, item_count, purchase_month, purchase_date,
    customer_state, category
  ) |>
  write_csv("olist_clean_orders_v2.csv")

cat("\nSaved olist_clean_orders_v2.csv successfully!\n")

# ==============================================================================
# ADD-ON 
# ==============================================================================

# 1. Seller cluster diagnostics & multi-seller share
multi_seller <- items |>
  filter(order_id %in% df_clean$order_id) |>
  group_by(order_id) |>
  summarise(n_sellers = n_distinct(seller_id), .groups = "drop") |>
  summarise(pct_multi_seller = round(mean(n_sellers > 1) * 100, 2))

seller_counts <- df_clean |> count(primary_seller)
cat("Unique sellers (clusters):", nrow(seller_counts), "\n")
cat("Sellers with 1-2 orders:", sum(seller_counts$n <= 2),
    "(", round(mean(seller_counts$n <= 2) * 100, 1), "%)\n")
print(multi_seller)

# 2. Verify 1-star share & P10 -> P90 freight ratio comparison
cat("\nShare of 1-star reviews (only_1star):", round(mean(df_clean$only_1star) * 100, 2), "%\n")

p10 <- quantile(df_clean$freight_ratio_10pct, 0.10)
p90 <- quantile(df_clean$freight_ratio_10pct, 0.90)

df_p10 <- df_clean |> mutate(freight_ratio_10pct = p10)
df_p90 <- df_clean |> mutate(freight_ratio_10pct = p90)

prob_p10 <- mean(predict(m1, newdata = df_p10, type = "response"))
prob_p90 <- mean(predict(m1, newdata = df_p90, type = "response"))
cat("H2 P10 -> P90 Avg Prob:", round(prob_p10, 4), "->", round(prob_p90, 4),
    "| Diff:", round(prob_p90 - prob_p10, 4), "\n")

# 3. State-clustered Standard Errors (additional robustness check)
ct_state <- coeftest(m1, vcov = vcovCL(m1, cluster = df_clean$customer_state))
cat("\n--- ROBUSTNESS 4: State-Clustered SEs (Beta, SE, z, p) ---\n")
print(round(ct_state[1:6, ], 4))

# 4. Model 2 with Early Delivery bracket (Reference = 0-7 days early / On-Time)
df_clean <- df_clean |>
  mutate(
    signed_delay = as.numeric(actual_date - estimated_date),
    delay_bracket_early = cut(
      signed_delay,
      breaks = c(-Inf, -8, 0, 3, 7, 14, Inf),
      labels = c("Early (>7d)", "On-Time (0-7d early)",
                 "1-3d Late", "4-7d Late", "8-14d Late", "15+d Late")
    ) |> relevel(ref = "On-Time (0-7d early)")
  )

m2_early <- glm(
  low_rating ~ delay_bracket_early + freight_ratio_10pct + promised_lead_time +
    item_count + product_value_100 + factor(customer_state) +
    factor(category) + factor(purchase_month),
  data = df_clean, family = binomial
)

ct_m2e <- coeftest(m2_early, vcov = vcovCL(m2_early, cluster = df_clean$primary_seller))
cat("\n--- MODEL 2 with Early (>7d) Bracket ---\n")
print(round(ct_m2e[1:10, ], 4))
cat("Model 2 (Early) Pseudo-R2:", round(1 - (m2_early$deviance / m2_early$null.deviance), 4),
    "| AIC:", round(AIC(m2_early), 1), "\n")

# 5. Stepwise Regression for freight_ratio_10pct (shows which confounder explains Fig 3)
s1 <- glm(low_rating ~ freight_ratio_10pct, data = df_clean, family = binomial)
s2 <- glm(low_rating ~ freight_ratio_10pct + promised_lead_time, data = df_clean, family = binomial)
s3 <- glm(low_rating ~ freight_ratio_10pct + promised_lead_time + factor(customer_state), data = df_clean, family = binomial)
s4 <- glm(low_rating ~ freight_ratio_10pct + promised_lead_time + factor(customer_state) + factor(category), data = df_clean, family = binomial)

step_freight <- rbind(
  "1. Raw (freight only)"        = coeftest(s1, vcov = vcovCL(s1, cluster = df_clean$primary_seller))["freight_ratio_10pct", ],
  "2. + Promised Lead Time"      = coeftest(s2, vcov = vcovCL(s2, cluster = df_clean$primary_seller))["freight_ratio_10pct", ],
  "3. + Customer State"          = coeftest(s3, vcov = vcovCL(s3, cluster = df_clean$primary_seller))["freight_ratio_10pct", ],
  "4. + Product Category"        = coeftest(s4, vcov = vcovCL(s4, cluster = df_clean$primary_seller))["freight_ratio_10pct", ],
  "5. Full Model 1 (+ Late/Etc)" = ct_m1["freight_ratio_10pct", ]
)
cat("\n--- STEPWISE CHECK FOR freight_ratio_10pct ---\n")
print(round(step_freight, 4))

# 6. Exact percentages on N = 95,560 to match Tableau Figure 2 & Figure 3 100%
cat("\n--- Exact Descriptive % (N = 95,560) ---\n")
df_clean |>
  group_by(delay_bracket) |>
  summarise(n = n(), neg_pct = round(mean(low_rating) * 100, 1)) |>
  print()

df_clean |>
  group_by(freight_group) |>
  summarise(n = n(), neg_pct = round(mean(low_rating) * 100, 1)) |>
  print()