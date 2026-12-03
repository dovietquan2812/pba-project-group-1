# ------------------------------------------------------------------------------
# 7. Extra Diagnostics & Deeper Insight (for Report Tables)
# ------------------------------------------------------------------------------

# A. Correlation Matrix (Table 1 in Report)
cor_vars <- df_clean %>%
  select(low_rating, late_delivery, delay_days, freight_ratio, delivery_time, item_count, product_value)
print(round(cor(cor_vars), 3))

# B. Model 2: Deeper Insight using delay_days (Model 2 in Report)
model2 <- glm(
  low_rating ~ late_delivery + delay_days + freight_ratio_10pct + delivery_time +
    item_count + product_value + factor(purchase_month),
  data = df_clean,
  family = binomial
)

results_m2 <- data.frame(
  Estimate   = coef(model2)[1:7],
  Odds_Ratio = exp(coef(model2)[1:7]),
  P_Value    = summary(model2)$coefficients[1:7, 4]
)
print(round(results_m2, 4))

# C. Multicollinearity Check (VIF) - install.packages("car") if needed
library(car)
print(vif(model))
print(vif(model2))

# D. Robustness Check: Winsorize freight_ratio at top 1% (remove extreme outliers)
p99 <- quantile(df_clean$freight_ratio_10pct, 0.99)
df_robust <- df_clean %>%
  mutate(freight_ratio_10pct = pmin(freight_ratio_10pct, p99))

model_robust <- glm(
  low_rating ~ late_delivery + freight_ratio_10pct + delivery_time +
    item_count + product_value + factor(purchase_month),
  data = df_robust,
  family = binomial
)

results_robust <- data.frame(
  Estimate   = coef(model_robust)[1:6],
  Odds_Ratio = exp(coef(model_robust)[1:6]),
  P_Value    = summary(model_robust)$coefficients[1:6, 4]
)
print(round(results_robust, 4))

