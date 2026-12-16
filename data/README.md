# Dataset Description

The dataset was provided as part of the Intelligence Cup
case competition focused on fuel retail, customer behaviour,
price sensitivity and customer retention.

## Dataset Overview

| Parameter | Value |
|---|---|
| File | dataset.xlsx |
| Format | Microsoft Excel |
| Customers | 33,146 |
| Customer-month observations | 298,314 |
| Observation period | September 2023 – May 2024 |
| Frequency | Monthly |
| Worksheets | 6 |
| File size | Approximately 43 MB |

## Dataset Structure

### 1. Customer Transactions (Данные)

The main panel dataset contains monthly customer-level
fuel purchase and pricing information.

Key variables:

- Customer ID
- Primary fuel station ID
- Fuel type
- Observation month
- Monthly fuel purchase volume (litres)
- Average fuel station price (RUB/litre)
- Average competitor price (RUB/litre)
- Price difference (RUB/litre)
- Purchase activity indicator
- Revenue and margin metrics
- Region
- Fuel density

### 2. Non-Fuel Purchases
(Покупки сопутствующих товаров)

- Customer ID
- Number of active purchase months
- Number of receipts
- Gross non-fuel revenue
- Net non-fuel revenue

### 3. Customer Information
(Информация о клиентах)

- Customer ID
- First purchase date
- Email marketing consent
- SMS marketing consent
- Mobile application availability
- Loyalty card status
- Push notification consent

### 4. Fuel Station Information
(Информация об АЗС)

- Fuel station ID
- Station type
- Management type
- Station format
- Operating hours
- Business division
- Location segment

### 5. Margins (Маржа)

- Fuel type
- Region
- Average margin (RUB/tonne)
- Average operating expenses (RUB/tonne)

### 6. Fuel Density (Плотность)

- Fuel type
- Fuel density

## Data Integration

The worksheets are connected through customer IDs,
fuel station IDs, fuel types and regions.

The combined dataset supports customer-level behavioural
analysis, profitability assessment and statistical modelling.

## Analytical Applications

- Exploratory data analysis
- Customer purchase behaviour analysis
- Competitive pricing analysis
- Churn risk modelling
- Customer profitability assessment
- Price sensitivity estimation
- Customer segmentation
- Targeted marketing scenario analysis

## Data Access

[Download the original dataset](dataset.xlsx)

The original worksheet names and column names are
preserved in Russian.