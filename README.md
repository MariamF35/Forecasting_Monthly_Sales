# 📊 Forecasting Monthly Sales Quantity

An interactive time-series forecasting and sales analytics project built using **R**. This project analyses historical retail data, explores sales patterns, segments customers, and predicts future monthly sales quantities using Seasonal ARIMA (SARIMA).

The project also features an interactive dashboard with multiple visualisations, including a 3D scatter plot, to make the analysis easier to understand.

---

## 🎯 Project Objectives

- Analyse historical retail sales data and identify meaningful patterns.
- Explore monthly sales quantity trends across different categories and regions.
- Understand customer purchasing behaviour through RFM analysis.
- Build a time-series forecasting model to predict future monthly sales quantities.
- Evaluate forecasting performance using statistical error metrics.
- Present the findings through an interactive visual dashboard.

## ✨ Key Features

### 1. Exploratory Data Analysis (EDA)
- Analysis of sales, quantity and profit.
- Category and sub-category performance.
- Regional and state-wise sales analysis.
- Customer segment analysis.
- Product performance and correlation analysis.
- Monthly sales trends and seasonality.

### 2. RFM Customer Segmentation

Customer segmentation based on:

- **Recency:** How recently a customer made a purchase.
- **Frequency:** How often a customer purchases.
- **Monetary:** How much a customer spends.

This helps identify different customer groups and understand purchasing behaviour.

### 3. Time-Series Forecasting

The project uses a **Seasonal Autoregressive Integrated Moving Average (SARIMA)** model.

Forecasting workflow:

1. Aggregate transaction data into monthly sales quantities.
2. Examine the time series and test stationarity using the Augmented Dickey-Fuller (ADF) test.
3. Perform seasonal decomposition.
4. Split the dataset into training and testing sets.
5. Search for suitable SARIMA parameters.
6. Select and evaluate the best-performing model.
7. Compare predicted values against actual values.
8. Forecast sales quantities for the next six months.

### 4. Model Evaluation

The forecasting model is evaluated using:

| Metric | Purpose |
|---|---|
| MAPE | Mean Absolute Percentage Error |
| MAE | Mean Absolute Error |
| RMSE | Root Mean Squared Error |
| AIC | Akaike Information Criterion |
| BIC | Bayesian Information Criterion |

These metrics help assess forecasting accuracy and model performance.

### 5. Interactive Dashboard

The project generates an HTML dashboard containing:

- Exploratory data analysis visualisations.
- Customer segmentation analysis.
- Actual vs. predicted sales quantity.
- Future six-month forecast.
- Forecasting diagnostics.
- Interactive 3D sales quantity visualisation.

The 3D graph explores the relationship between year, month and quantity sold.

---

## 🛠️ Technologies Used

| Technology | Purpose |
|---|---|
| R | Data analysis and forecasting |
| RStudio | Development environment |
| Tidyverse | Data manipulation and analysis |
| Lubridate | Date and time processing |
| Forecast | SARIMA modelling and forecasting |
| urca | Stationarity testing |
| Plotly | Interactive visualisations |
| HTMLtools | Dashboard generation |
| Scales | Graph formatting |
| LMtest | Statistical model diagnostics |

---

## 📁 Dataset

**Sample - Superstore.csv**

The project uses the Sample Superstore retail dataset, which contains transaction-level information such as:

- Order Date
- Customer information
- Product Category and Sub-Category
- Sales
- Quantity
- Profit
- Discount
- Region and State

The forecasting target is **Quantity**, representing the number of units sold.

---

## ⚙️ Installation and Setup

### Prerequisites

- [R](https://cran.r-project.org/)
- [RStudio Desktop](https://posit.co/download/rstudio-desktop/)

### 1. Clone the repository

```bash
git clone https://github.com/your-username/your-repository.git
```

### 2. Navigate to the project folder

```bash
cd your-repository
```

### 3. Keep the dataset and R script together

```text
Forecasting-Monthly-Sales-Quantity/
│
├── Sample - Superstore.csv
├── Sales_Quantity_Forecasting_Dashboard.R
├── README.md
└── Sales_Quantity_Dashboard.html  (generated after execution)
```

### 4. Open the R script

Open `Sales_Quantity_Forecasting_Dashboard.R` in RStudio.

### 5. Install the required packages

Run the following in the RStudio Console:

```r
packages <- c(
  "tidyverse",
  "lubridate",
  "plotly",
  "forecast",
  "urca",
  "lmtest",
  "scales",
  "maps",
  "htmltools"
)

install.packages(packages)
```

### 6. Run the project

Execute the entire R script.

Once execution is complete, the interactive dashboard will be generated as:

```text
Sales_Quantity_Dashboard.html
```

Open the HTML file in a browser to explore the visualisations.

---

## 🔮 Forecasting Configuration

The project is currently configured to:

- Forecast monthly sales quantity.
- Use the Furniture category by default.
- Generate a six-month future forecast.
- Search for suitable SARIMA parameters.
- Evaluate the model using a train-test split.

To analyse all product categories instead of Furniture, change:

```r
FILTER_CATEGORY <- "Furniture"
```

to:

```r
FILTER_CATEGORY <- NULL
```

---

## Results

![Dashboard 1](Results/dashboard1.PNG)
![Dashboard 2](Results/dashboard2.PNG)
![Dashboard 3](Results/dashboard3.PNG)
![Dashboard 4](Results/dashboard4.PNG)
![Dashboard 5](Results/dashboard5.PNG)
![Dashboard 6](Results/dashboard6.PNG)
![Dashboard 7](Results/dashboard7.PNG)
![6 months forecast](Results/6 months forecast.png)

---

## 📈 Expected Outcomes

The project aims to provide insights into:

- Historical monthly sales quantity patterns.
- Seasonal variations in purchasing behaviour.
- Product and regional performance.
- Customer purchasing patterns.
- Future sales quantity trends.
- The accuracy and limitations of time-series forecasting.

---

## 🚀 Future Improvements

- Compare SARIMA with other forecasting models such as Prophet and exponential smoothing.
- Incorporate additional external variables and evaluate their predictive value.
- Add category-wise and sub-category-wise forecasting.
- Develop an interactive dashboard with user-selectable filters.
- Explore machine learning approaches for sales quantity prediction.

---

## 👩‍💻 Author

**Mariam Fatima**
**Mahek Khan**
**M Trisha**

- GitHub: [@MariamF35](https://github.com/MariamF35)
- GitHub: [@mahekkhan29](https://github.com/mahekkhan29)
- GitHub: [@trisha3813](https://github.com/trisha3813)

---

*This project explores the application of statistical time-series modelling and data visualisation to retail sales forecasting.*
