library(dplyr)
library(ggplot2)

orders <- read.csv("C:/Project/pba-project-group-1/archive/olist_orders_dataset.csv")
reviews <- read.csv("C:/Project/pba-project-group-1/archive/olist_order_reviews_dataset.csv")
items <- read.csv("C:/Project/pba-project-group-1/archive/olist_order_items_dataset.csv")

# Group items by order_id and calculate total shipping fees
items_summary <- items |> group_by(order_id) |>
                          summarise(
                            shipping_fees = sum(freight_value, na.rm = TRUE),
                            .groups = "drop"
                          )

# Sort reviews by order_id and review date (newest first)
reviews_summary <- reviews |>
                   arrange(order_id, desc(review_answer_timestamp)) |>
                   distinct(order_id, .keep_all = TRUE)

# Merge orders with shipping fees and customer reviews
merged_data <- orders |> 
    left_join(items_summary, by = "order_id") |>
    left_join(
      reviews_summary |> 
        select(order_id, review_score),
      by = "order_id"
    )


analysis_data <- merged_data |>
              filter(
                order_status == "delivered",
                !is.na(order_delivered_customer_date),
                !is.na(order_estimated_delivery_date),
                !is.na(shipping_fees),
                !is.na(review_score)
              ) |>
  mutate(
    delay_days = as.integer(
      as.Date(order_delivered_customer_date) -
      as.Date(order_estimated_delivery_date)  # Calculate delivery delay in days
    ), # Create a binary variable for negative reviews
    negative_review = ifelse(review_score <= 2, 1, 0) 
  )

# Remove observations with missing delay or review values
delay_summary <- analysis_data |>
  filter(
    !is.na(delay_days),
    !is.na(negative_review)
  ) |>
  mutate(
    delay_group = case_when(
      delay_days <= 0 ~ "On time / Early",
      delay_days <= 3 ~ "1-3 days late",
      delay_days <= 7 ~ "4-7 days late",
      delay_days > 7 ~ "More than 7 days late"
    )
  ) |>
  group_by(delay_group) |>
  summarise(
    n_orders = n(),
    # Calculate the percentage of negative reviews
    negative_rate = mean(negative_review) * 100,
    .groups = "drop"
  )


ggplot(
  delay_summary,
  aes(x = delay_group, y = negative_rate)
) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Delivery Delays and Negative Customer Reviews",
    x = "Delivery Delay",
    y = "Negative Reviews (%)"
  ) +
  theme_minimal()

