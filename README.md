# Customer Segmentation & Purchase Behaviour Analysis (RFM + Clustering)

MSc Data Science dissertation project, University of Essex.

## Problem
How can an e-commerce business move beyond generic marketing by identifying its most valuable customers and understanding their behaviour?

## Data
Olist Brazilian E-Commerce public dataset. Four tables (customers, orders, items and payments) were merged into 115,000+ records. After filtering to delivered orders (96,478) and cleaning the data, 91,506 customers were analysed.

## Method
1. Cleaned and merged the data, removed records with missing values and trimmed the top 1% of outliers in Recency and Monetary.
2. Calculated Recency, Frequency and Monetary (RFM) values for each customer and standardised them with z-scores.
3. Compared K-Means, Hierarchical clustering and DBSCAN, and evaluated them with silhouette scores.

## Results
| Algorithm | Clusters | Silhouette score | Noise points |
|---|---|---|---|
| K-Means | 4 | 0.4759 | 0 |
| Hierarchical | 4 | 0.4794 | 0 |
| DBSCAN | 5 | 0.6778 | 48 |

DBSCAN had the highest silhouette score but produced imbalanced, less actionable clusters. K-Means was chosen as the final model because it gave balanced, interpretable customer segments.

K-Means segments:
- **Champions:** 2,698 customers, recent and frequent buyers (average 2.1 orders), average spend R$344
- **High-Value At-Risk:** 5,665 customers, highest spenders (average R$801) who have not purchased recently
- **Needs Activation:** 83,143 customers (two clusters combined), mostly one-time, low-spending buyers, average spend about R$130

## Recommendations
- Reward Champions with loyalty programmes and exclusive offers.
- Run personalised win-back campaigns for High-Value At-Risk customers.
- Use targeted follow-up promotions to encourage repeat purchases from Needs Activation customers.

## Limitations
The analysis uses transactional data only and is specific to the Olist platform.

## Tools
R

## Files
- `software-1 (1).R`: analysis code

## How to run
Run the script in RStudio. Place the Olist customers, orders, order items
and order payments files in the same folder, and check that the file names
and date format match the code.

## Known limitation
Payment values may be counted more than once for orders with several items,
so monetary results may be overstated.
