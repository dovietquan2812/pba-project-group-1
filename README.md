# Do Delivery Delays or Higher Shipping Costs Matter More?
### Evidence from Brazilian E-Commerce

**Team (Group 1):** Long Tran The, Quan Do Viet, Hoang Nguyen Duc
**Proposal date:** October 22, 2026

📄 Full proposal: [Data Proposal.pdf](Data%20Proposal.pdf)

---

## 1. Research Question

How are delivery delays and higher shipping fees related to customer satisfaction in Brazilian e-commerce, and is one of them more strongly associated with negative customer reviews?

The research question is **associational (descriptive), not causal**. The study aims to describe and explore possible relationships between delivery performance, delivery costs, and customer satisfaction. The findings can help online businesses understand which aspects of delivery to focus on to provide a positive customer experience and, in turn, earn positive feedback.

## 2. Hypotheses

| | Hypothesis | Rationale |
|---|---|---|
| **H1** | Orders delivered after the expected delivery date are more likely to receive negative reviews. | Customers set expectations based on the promised delivery date. Missing it may frustrate them. |
| **H2** | Higher freight costs relative to the value of the items purchased are associated with negative reviews. | When shipping is expensive compared to the item price, customers may feel they overpaid. |
| **H3** | Delivery delays are more strongly associated with negative reviews than shipping costs. | The buyer knows the freight cost before buying, but delays are outside their control and still disappoint them. |

## 3. Data

**Source:** [Brazilian E-Commerce Public Dataset by Olist](https://www.kaggle.com/datasets/olistbr/brazilian-ecommerce) (Kaggle)

- 100,000+ orders placed on the Olist marketplace, 2016–2018
- Includes order details, product prices, freight costs, delivery dates, and customer reviews (collected by Olist after delivery)

**Files used:**
- `olist_orders_dataset.csv`: order status, purchase and delivery dates (estimated and actual)
- `olist_order_items_dataset.csv`: product prices and freight costs per item
- `olist_order_reviews_dataset.csv`: customer satisfaction scores (1–5)

**Unit of observation:** one customer order (one row per order ID).
The analysis focuses on delivered orders that have review scores and delivery dates. Item-level prices and freight costs are aggregated to the order level, and orders with multiple reviews are checked so that each order is counted only once.

## 4. Variables

| Variable | Meaning | Unit |
|---|---|---|
| `review_score` | Customer satisfaction score | 1–5 stars |
| `low_rating` | Negative customer review | 1–2 stars |
| `late_delivery` | Delivery was late | Binary |
| `delay_days` | Days past the expected delivery date | Days |
| `freight_value` | Shipping cost for the order | BRL |
| `product_value` | Price of goods in the order | BRL |
| `freight_ratio` | Freight cost ÷ price of goods | Ratio |
| `delivery_time` | Time from purchase to actual delivery | Days |
| `item_count` | Number of items in the order | Count |
| `purchase_month` | Month of purchase | Month |

## 5. Proposed Analysis

- **Outcome:** `low_rating` (1 = negative review, 0 = positive review)
- **Key predictors:**
  - `late_delivery` = 1 if the actual delivery date is after the estimated date, otherwise 0
  - `freight_ratio = freight_value / product_value`

**Steps:**
1. Descriptive statistics and charts comparing negative-review rates by delivery status and freight cost category.
2. Regression analysis to test whether the relationships are statistically significant while controlling for other order characteristics.

Because the predictors are on different scales, the study compares **changes in the likelihood of a negative review** rather than raw coefficients. Examples: how many times more likely a late order is to get a negative review than an on-time order, and how a change in freight ratio shifts the log-odds of a negative review.

## 6. Expected Evidence

| | Supports | Contradicts |
|---|---|---|
| **H1** | Late orders have a higher negative-review rate, and the link remains after controls. | Rates are similar, or the link disappears after controls. |
| **H2** | Higher freight ratio is linked to a higher chance of a negative review, even after controls. | No positive association, or a negative one. |
| **H3** | Delay has a larger association with negative reviews than freight ratio. | Freight costs matter more, or the difference is not consistent enough to rank them. |

## 7. Limitations

Results show **statistical associations, not causal effects**. Other factors such as product quality, seller reputation, and customer expectations may also affect negative review rates.

---

**Data source:** Olist. (n.d.). *Brazilian E-Commerce Public Dataset by Olist*. Kaggle.