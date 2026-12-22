# ============================================================
# SUPERSTORE EDA + RFM + SALES FORECASTING
# R conversion of Notebook 2:
# superstore-eda-rfm-sales-forecasting-mape-9-98.ipynb
#
# IMPORTANT:
# - This is an R translation of the notebook's workflow.
# - The original forecasting target is Sales (revenue), not Quantity.
# - To forecast monthly sales quantity, change the aggregation target
#   from Sales to Quantity in Section 6 and update plot labels.
# ============================================================

# ----------------------------
# 1. INSTALL / LOAD LIBRARIES
# ----------------------------
packages <- c(
  "tidyverse", "lubridate", "plotly", "forecast",
  "lmtest", "scales", "htmltools", "urca"
)
missing_packages <- packages[!packages %in% rownames(installed.packages())]
options(repos = c(CRAN = "https://cloud.r-project.org"))
if (length(missing_packages) > 0) install.packages(missing_packages, dependencies = TRUE, type = "binary")
invisible(lapply(packages, library, character.only = TRUE))

options(scipen = 999)
theme_set(theme_minimal())

# ----------------------------
# 2. LOAD AND INSPECT DATA
# ----------------------------
# Change this path to the location of your CSV file.
df <- read.csv(
  "Sample - Superstore.csv",
  fileEncoding = "Windows-1252",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

glimpse(df)
head(df)
summary(df)
sapply(df, function(x) sum(is.na(x)))

# Convert date columns. The source file commonly uses m/d/Y.
df <- df %>%
  mutate(
    `Order Date` = as.Date(`Order Date`, format = "%m/%d/%Y"),
    `Ship Date`  = as.Date(`Ship Date`,  format = "%m/%d/%Y")
  )

# ----------------------------
# 3. DATA CLEANING
# ----------------------------
cat("Duplicate records:", sum(duplicated(df)), "\n")
df <- distinct(df)

cat("Total missing values:", sum(is.na(df)), "\n")
cat("Countries in dataset:", paste(unique(df$Country), collapse = ", "), "\n")

# The source notebook removes Row ID and Country because it contains
# only one country. Keep Country if your own file contains multiple.
drop_cols <- intersect(c("Row ID", "Country"), names(df))
df <- df %>% select(-all_of(drop_cols))

summary(df)

# ----------------------------
# 4. EXPLORATORY DATA ANALYSIS
# ----------------------------

# 4.1 Product count, revenue and profit by category
type_of_products <- df %>%
  group_by(Category) %>%
  summarise(count = sum(Quantity, na.rm = TRUE), .groups = "drop") %>%
  rename(`Types of Products` = Category)

products_w_sales <- df %>%
  group_by(Category) %>%
  summarise(Sales = sum(Sales, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(Sales)) %>%
  rename(`Types of Products` = Category)

products_w_profit <- df %>%
  group_by(Category) %>%
  summarise(Profit = sum(Profit, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(Profit)) %>%
  rename(`Types of Products` = Category)

print(type_of_products)
print(products_w_sales)
print(products_w_profit)

category_colors <- c(
  "Technology" = "#b1e7cd",
  "Furniture" = "#6C8C9E",
  "Office Supplies" = "#be9b7b"
)

# Three category charts (equivalent to the Python subplot)
p_quantity <- plot_ly(
  type_of_products, x = ~`Types of Products`, y = ~count,
  type = "bar", name = "Quantity",
  marker = list(color = unname(category_colors[type_of_products$`Types of Products`]))
) %>% layout(title = "PRODUCT DISTRIBUTION BY SALES QUANTITY",
             xaxis = list(title = "Product Type"),
             yaxis = list(title = "Sales Quantity"))

p_revenue <- plot_ly(
  products_w_sales, x = ~`Types of Products`, y = ~Sales,
  type = "bar", name = "Revenue",
  marker = list(color = unname(category_colors[products_w_sales$`Types of Products`]))
) %>% layout(title = "PRODUCT DISTRIBUTION BY REVENUE",
             xaxis = list(title = "Product Type"), yaxis = list(title = "Revenue ($)"))

p_profit <- plot_ly(
  products_w_profit, x = ~`Types of Products`, y = ~Profit,
  type = "bar", name = "Profit",
  marker = list(color = unname(category_colors[products_w_profit$`Types of Products`]))
) %>% layout(title = "PRODUCT DISTRIBUTION BY PROFIT",
             xaxis = list(title = "Product Type"), yaxis = list(title = "Profit ($)"))


# 4.2 Sales and profit by category and sub-category
category_sales_profit <- df %>%
  group_by(Category, `Sub-Category`) %>%
  summarise(
    total_sales = sum(Sales, na.rm = TRUE),
    total_profit = sum(Profit, na.rm = TRUE),
    .groups = "drop"
  )

p_subcat_sales <- plot_ly(
  category_sales_profit %>% arrange(total_sales),
  x = ~total_sales, y = ~`Sub-Category`, color = ~Category,
  type = "bar", orientation = "h"
) %>% layout(title = "TOTAL REVENUE BY SUB-CATEGORY AND MAIN CATEGORY",
             xaxis = list(title = "Total Revenue"), yaxis = list(title = "Sub-Category"))

p_subcat_profit <- plot_ly(
  category_sales_profit %>% arrange(total_profit),
  x = ~total_profit, y = ~`Sub-Category`, color = ~Category,
  type = "bar", orientation = "h"
) %>% layout(title = "TOTAL PROFIT BY SUB-CATEGORY AND MAIN CATEGORY",
             xaxis = list(title = "Total Profit"), yaxis = list(title = "Sub-Category"))

# 4.3 Profit distribution by sub-category
p_profit_box <- plot_ly(
  df, x = ~`Sub-Category`, y = ~Profit,
  color = ~Category, type = "box"
) %>% layout(title = "PROFIT DISTRIBUTION BY SUB-CATEGORY",
             xaxis = list(title = "Sub-Category"),
             yaxis = list(title = "Profit"))

# 4.4 Monthly revenue and profit trends
time_trend <- df %>%
  mutate(Month = floor_date(`Order Date`, "month")) %>%
  group_by(Month) %>%
  summarise(
    total_sales = sum(Sales, na.rm = TRUE),
    total_profit = sum(Profit, na.rm = TRUE),
    .groups = "drop"
  )

p_time_trend <- plot_ly(time_trend, x = ~Month) %>%
  add_lines(y = ~total_sales, name = "Revenue") %>%
  add_lines(y = ~total_profit, name = "Profit") %>%
  layout(title = "Revenue and Profit Trends Over Time (Monthly)",
         xaxis = list(title = "Date"), yaxis = list(title = "Amount"))

# 4.5 Region-wise sales and profit
region_sales_profit <- df %>%
  group_by(Region) %>%
  summarise(
    total_sales = sum(Sales, na.rm = TRUE),
    total_profit = sum(Profit, na.rm = TRUE),
    .groups = "drop"
  )

p_region_sales <- plot_ly(
  region_sales_profit %>% arrange(total_sales),
  x = ~total_sales, y = ~Region, type = "bar",
  orientation = "h", name = "Total Sales"
) %>% layout(title = "Total Revenue by Region", xaxis = list(title = "Total Revenue ($)"))

p_region_profit <- plot_ly(
  region_sales_profit %>% arrange(total_profit),
  x = ~total_profit, y = ~Region, type = "bar",
  orientation = "h", name = "Total Profit"
) %>% layout(title = "Total Profit by Region", xaxis = list(title = "Total Profit ($)"))


# 4.6 State-level revenue and profit table
data_sum_by_states <- df %>%
  group_by(State) %>%
  summarise(
    Sales = sum(Sales, na.rm = TRUE),
    Profit = sum(Profit, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Sales))
print(data_sum_by_states)

# 4.7 Customer segment sales and profit
segment_summary <- df %>%
  group_by(Segment) %>%
  summarise(
    Sales = sum(Sales, na.rm = TRUE),
    Profit = sum(Profit, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Sales)) %>%
  mutate(
    cumperc_sales = cumsum(Sales) / sum(Sales) * 100,
    cumperc_profit = cumsum(Profit) / sum(Profit) * 100
  )
print(segment_summary)

p_segment <- plot_ly(segment_summary, x = ~Segment) %>%
  add_bars(y = ~Sales, name = "Sales") %>%
  add_bars(y = ~Profit, name = "Profit") %>%
  add_lines(y = ~cumperc_sales, name = "% Cumulative Sales",
            yaxis = "y2", mode = "lines+markers") %>%
  add_lines(y = ~cumperc_profit, name = "% Cumulative Profit",
            yaxis = "y2", mode = "lines+markers") %>%
  layout(
    title = "Total Sales and Profit by Customer Segment",
    barmode = "group",
    yaxis = list(title = "Sales / Profit"),
    yaxis2 = list(title = "Cumulative Percentage", overlaying = "y",
                  side = "right", range = c(0, 110))
  )

# 4.8 Top five products by revenue
top_products <- df %>%
  group_by(`Product Name`) %>%
  summarise(
    Sales = sum(Sales, na.rm = TRUE),
    Profit = sum(Profit, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Sales)) %>%
  slice_head(n = 5) %>%
  arrange(Sales)

p_top_products <- plot_ly(top_products, y = ~`Product Name`) %>%
  add_bars(x = ~Sales, name = "Revenue", orientation = "h") %>%
  add_bars(x = ~Profit, name = "Profit", orientation = "h") %>%
  layout(title = "TOP 5 PRODUCTS WITH HIGHEST REVENUE & PROFIT",
         xaxis = list(title = "Value ($)"), yaxis = list(title = "Product Name"),
         barmode = "group")

# 4.9 Correlation analysis
correlation_matrix <- round(
  cor(df %>% select(Sales, Profit, Discount), use = "complete.obs"), 2
)
print(correlation_matrix)
p_correlation <- plot_ly(
  x = colnames(correlation_matrix),
  y = rownames(correlation_matrix),
  z = correlation_matrix,
  type = "heatmap",
  colors = colorRamp(c("#b2182b", "#f7f7f7", "#2166ac"))
) %>% layout(title = "CORRELATION HEATMAP BETWEEN SALES, PROFIT AND DISCOUNT")

# ----------------------------
# 5. RFM ANALYSIS
# ----------------------------
latest_date <- max(df$`Order Date`, na.rm = TRUE)

rfm <- df %>%
  group_by(`Customer Name`) %>%
  summarise(
    Recency = as.numeric(latest_date - max(`Order Date`, na.rm = TRUE)),
    Frequency = n_distinct(`Order ID`),
    Monetary = sum(Sales, na.rm = TRUE),
    .groups = "drop"
  )

# Quantile scoring. ntile gives five approximately equal-sized groups.
rfm <- rfm %>%
  mutate(
    R_Score = 6L - ntile(Recency, 5),
    F_Score = ntile(Frequency, 5),
    M_Score = ntile(Monetary, 5),
    RFM_Score = paste0(R_Score, F_Score, M_Score),
    Segment = case_when(
      R_Score >= 4 & F_Score >= 4 & M_Score >= 4 ~ "VIP",
      R_Score >= 4 & F_Score >= 3 ~ "Loyal",
      R_Score <= 2 & F_Score >= 4 ~ "At Risk",
      R_Score <= 2 & F_Score <= 2 ~ "Lost",
      TRUE ~ "Potential"
    )
  )

df_rfm <- rfm %>%
  select(`Customer Name`, Recency, Frequency, Monetary,
         R_Score, F_Score, M_Score, RFM_Score, Segment)
print(head(df_rfm, 10))

segment_rfm_summary <- df_rfm %>%
  group_by(Segment) %>%
  summarise(
    Customer_Count = n(),
    Total_Revenue = sum(Monetary),
    .groups = "drop"
  ) %>%
  arrange(Customer_Count)
print(segment_rfm_summary)

p_rfm_segments <- plot_ly(segment_rfm_summary, x = ~Segment) %>%
  add_bars(y = ~Customer_Count, name = "Number of Customers") %>%
  add_lines(y = ~Total_Revenue, name = "Total Revenue ($)",
            yaxis = "y2", mode = "lines+markers") %>%
  layout(
    title = "CUSTOMER AND REVENUE DISTRIBUTION BY RFM GROUP",
    yaxis = list(title = "Number of Customers"),
    yaxis2 = list(title = "Total Revenue ($)", overlaying = "y", side = "right")
  )

rfm_summary <- rfm %>%
  group_by(Segment) %>%
  summarise(
    Recency = mean(Recency),
    Frequency = mean(Frequency),
    Monetary = mean(Monetary),
    .groups = "drop"
  )
rfm_matrix <- as.matrix(rfm_summary %>% select(Recency, Frequency, Monetary))
rownames(rfm_matrix) <- rfm_summary$Segment
p_rfm_heatmap <- plot_ly(
  x = colnames(rfm_matrix), y = rownames(rfm_matrix), z = rfm_matrix,
  type = "heatmap", colors = "YlGnBu"
) %>% layout(title = "RFM HEATMAP - CUSTOMER BEHAVIOR ANALYSIS")

# ============================================================
# 6. SALES FORECASTING MODEL
# ============================================================

# 6.1 DATA PREPARATION
# The original notebook filters to Furniture. Set FILTER_CATEGORY to
# NULL to use all categories.
FILTER_CATEGORY <- "Furniture"
USE_EXOG <- TRUE
FORECAST_HORIZON <- 6

df_ts <- df %>%
  mutate(`Order Date` = as.Date(`Order Date`)) %>%
  { if (!is.null(FILTER_CATEGORY)) filter(., Category == FILTER_CATEGORY) else . } %>%
  select(`Order Date`, Quantity, Profit, Discount) %>%
  arrange(`Order Date`)

cat("Missing values in time-series columns:\n")
print(sapply(df_ts, function(x) sum(is.na(x))))

daily <- df_ts %>%
  group_by(ds = `Order Date`) %>%
  summarise(
    y = sum(Quantity, na.rm = TRUE),
    Profit = sum(Profit, na.rm = TRUE),
    Discount = mean(Discount, na.rm = TRUE),
    .groups = "drop"
  )

monthly <- daily %>%
  mutate(ds = floor_date(ds, "month")) %>%
  group_by(ds) %>%
  summarise(
    y = sum(y, na.rm = TRUE),
    Profit = sum(Profit, na.rm = TRUE),
    Discount = mean(Discount, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(ds) %>%
  mutate(
    y_original = y,
    month = month(ds),
    year = year(ds)
  )

cat("\nTotal months:", nrow(monthly), "\n")
cat("From", as.character(min(monthly$ds)), "to",
    as.character(max(monthly$ds)), "\n")
print(head(monthly))

# Monthly quantity history chart
p_monthly_quantity <- plot_ly(
  monthly, x = ~ds, y = ~y,
  type = "scatter", mode = "lines+markers",
  name = "Monthly Quantity"
) %>% layout(
  title = "Historical Monthly Sales Quantity",
  xaxis = list(title = "Month"),
  yaxis = list(title = "Quantity (units)")
)

# Interactive 3D chart: Year x Month x Quantity, coloured by Profit
p_3d <- plot_ly(
  data = monthly,
  x = ~year, y = ~month, z = ~y,
  type = "scatter3d", mode = "markers+lines",
  color = ~Profit,
  colors = c("#b2182b", "#f7f7f7", "#2166ac"),
  text = ~paste0(
    "Month: ", format(ds, "%b %Y"),
    "<br>Quantity: ", y,
    "<br>Profit: $", round(Profit, 2)
  ),
  hoverinfo = "text",
  marker = list(size = 5)
) %>% layout(
  title = "3D Monthly Quantity Analysis",
  scene = list(
    xaxis = list(title = "Year"),
    yaxis = list(title = "Month"),
    zaxis = list(title = "Quantity Sold")
  )
)


# NOTE: This monthly aggregation follows the original notebook's logic.
# It sums Sales and Profit and averages Discount within each month.

# 6.2 STATIONARITY TEST
# Augmented Dickey-Fuller test using urca (avoids tseries/quadprog).
test_stationarity <- function(x, title = "Series") {
  x <- na.omit(as.numeric(x))
  result <- urca::ur.df(x, type = "drift", lags = 1, selectlags = "AIC")
  cat("\nADF Test for", title, "\n")
  print(summary(result))
  statistic <- as.numeric(result@teststat[1])
  critical_5 <- as.numeric(result@cval[1, "5pct"])
  cat("ADF statistic:", statistic, "\n")
  cat("5% critical value:", critical_5, "\n")
  stationary <- statistic < critical_5
  if (stationary) {
    cat("Series is STATIONARY at the 5% level.\n")
  } else {
    cat("Series is NOT STATIONARY at the 5% level.\n")
  }
  invisible(if (stationary) 0 else 1)
}

p_value <- test_stationarity(monthly$y, "Quantity (Original)")
if (p_value > 0) {
  monthly$y_diff <- c(NA, diff(monthly$y))
  test_stationarity(monthly$y_diff, "Quantity (First Difference)")
}

# 6.3 SEASONAL DECOMPOSITION
cat("\nSeasonal decomposition...\n")
if (nrow(monthly) >= 24) {
  monthly_ts <- ts(
    monthly$y,
    start = c(year(min(monthly$ds)), month(min(monthly$ds))),
    frequency = 12
  )
  decomp <- decompose(monthly_ts, type = "additive")
  decomp_df <- tibble(
    Date = monthly$ds,
    Observed = as.numeric(monthly_ts),
    Trend = as.numeric(decomp$trend),
    Seasonal = as.numeric(decomp$seasonal),
    Random = as.numeric(decomp$random)
  )
  p_decomposition <- plot_ly(decomp_df, x = ~Date) %>%
    add_lines(y = ~Observed, name = "Observed") %>%
    add_lines(y = ~Trend, name = "Trend") %>%
    add_lines(y = ~Seasonal, name = "Seasonal") %>%
    add_lines(y = ~Random, name = "Random") %>%
    layout(
      title = "Monthly Quantity Decomposition",
      xaxis = list(title = "Month"),
      yaxis = list(title = "Quantity / component")
    )
} else {
  warning("At least 24 monthly observations are recommended for seasonal decomposition.")
  p_decomposition <- plot_ly() %>% layout(
    title = "Seasonal decomposition unavailable",
    annotations = list(list(
      text = "At least 24 monthly observations are required.",
      x = 0.5, y = 0.5, showarrow = FALSE
    ))
  )
}

# 6.4 TRAIN / TEST SPLIT
H <- FORECAST_HORIZON
if (nrow(monthly) <= H + 12) {
  stop("Not enough monthly observations for the selected train/test split.")
}
train <- monthly[seq_len(nrow(monthly) - H), ]
test <- monthly[(nrow(monthly) - H + 1):nrow(monthly), ]

cat("\nTrain months:", nrow(train), " Test months:", nrow(test), "\n")
cat("Train period:", as.character(min(train$ds)), "to",
    as.character(max(train$ds)), "\n")
cat("Test period:", as.character(min(test$ds)), "to",
    as.character(max(test$ds)), "\n")

# Exogenous variables: future values are estimated using TRAIN means,
# so actual test-period Profit/Discount values are not leaked.
get_exog_train <- function(data) {
  if (USE_EXOG) as.matrix(data %>% select(Profit, Discount)) else NULL
}
get_exog_forecast <- function(train_data, n_ahead) {
  if (!USE_EXOG) return(NULL)
  cbind(
    Profit = rep(mean(train_data$Profit, na.rm = TRUE), n_ahead),
    Discount = rep(mean(train_data$Discount, na.rm = TRUE), n_ahead)
  )
}

cat("\nExogenous variables strategy:\n")
if (USE_EXOG) {
  cat("Using Profit and Discount; future values use training-period means.\n")
  cat("Mean Profit:", mean(train$Profit, na.rm = TRUE), "\n")
  cat("Mean Discount:", mean(train$Discount, na.rm = TRUE), "\n")
} else {
  cat("Not using exogenous variables.\n")
}

# 6.5 / 6.6 GRID SEARCH AND VALIDATION
mape <- function(actual, predicted) {
  keep <- !is.na(actual) & !is.na(predicted) & actual != 0
  if (!any(keep)) return(NA_real_)
  mean(abs((actual[keep] - predicted[keep]) / actual[keep])) * 100
}
mae <- function(actual, predicted) {
  mean(abs(actual - predicted), na.rm = TRUE)
}
rmse <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2, na.rm = TRUE))
}

p_vals <- 0:2
d_vals <- 1
q_vals <- 0:2
P_vals <- 0:1
D_vals <- 1
Q_vals <- 0:1

orders <- expand.grid(p = p_vals, d = d_vals, q = q_vals)
seasonal_orders <- expand.grid(P = P_vals, D = D_vals, Q = Q_vals)

valid_models <- list()
best <- NULL
counter <- 0L
total_models <- nrow(orders) * nrow(seasonal_orders)
cat("\nGRID SEARCH -", total_models, "candidate models\n")

for (i in seq_len(nrow(orders))) {
  for (j in seq_len(nrow(seasonal_orders))) {
    counter <- counter + 1L
    ord <- as.integer(orders[i, c("p", "d", "q")])
    sord <- c(as.integer(seasonal_orders[j, c("P", "D", "Q")]), 12)

    tryCatch({
      x_train <- get_exog_train(train)
      fit <- forecast::Arima(
        ts(train$y, frequency = 12),
        order = ord,
        seasonal = list(order = sord[1:3], period = 12),
        xreg = x_train,
        include.constant = TRUE,
        method = "ML"
      )

      x_future <- get_exog_forecast(train, H)
      pred_obj <- forecast::forecast(fit, h = H, xreg = x_future)
      pred_mean <- as.numeric(pred_obj$mean)

      if (anyNA(pred_mean)) next
      if (max(pred_mean) > max(train$y, na.rm = TRUE) * 3 ||
          min(pred_mean) < -abs(mean(train$y, na.rm = TRUE))) next

      this_mape <- mape(test$y, pred_mean)
      this_mae <- mae(test$y, pred_mean)
      this_rmse <- rmse(test$y, pred_mean)
      lb <- tryCatch(
        Box.test(residuals(fit), lag = min(10, floor(length(residuals(fit)) / 5)),
                 type = "Ljung-Box")$p.value,
        error = function(e) NA_real_
      )

      item <- list(
        order = ord, seasonal_order = sord,
        mape = this_mape, mae = this_mae, rmse = this_rmse,
        aic = AIC(fit), bic = BIC(fit), lb_pval = lb, model = fit
      )
      valid_models[[length(valid_models) + 1L]] <- item

      cat(sprintf(
        "[%02d] (%d,%d,%d) x (%d,%d,%d,12) | MAPE %.2f%% | MAE %.2f | AIC %.1f\n",
        counter, ord[1], ord[2], ord[3],
        sord[1], sord[2], sord[3], this_mape, this_mae, AIC(fit)
      ))

      if (is.null(best) ||
          this_mape < best$mape ||
          (this_mape == best$mape && AIC(fit) < best$aic)) {
        best <- item
        cat("  New best model. MAPE =", round(this_mape, 2), "%\n")
      }
    }, error = function(e) {
      # Some SARIMA combinations do not converge; skip and continue.
      invisible(NULL)
    })
  }
}

# 6.7 MODEL RESULTS
if (is.null(best)) stop("No valid SARIMA model was found. Try reducing the grid.")

cat("\nBEST MODEL\n")
print(best[c("order", "seasonal_order", "mape", "mae", "rmse",
             "aic", "bic", "lb_pval")])

if (length(valid_models) > 0) {
  model_table <- tibble(
    order = vapply(valid_models, function(x)
      paste(x$order, collapse = ","), character(1)),
    seasonal_order = vapply(valid_models, function(x)
      paste(x$seasonal_order, collapse = ","), character(1)),
    MAPE = vapply(valid_models, `[[`, numeric(1), "mape"),
    MAE = vapply(valid_models, `[[`, numeric(1), "mae"),
    RMSE = vapply(valid_models, `[[`, numeric(1), "rmse"),
    AIC = vapply(valid_models, `[[`, numeric(1), "aic"),
    BIC = vapply(valid_models, `[[`, numeric(1), "bic"),
    Ljung_Box_p = vapply(valid_models, `[[`, numeric(1), "lb_pval")
  ) %>% arrange(MAPE)
  print(head(model_table, 5))
}

# 6.8 MODEL SUMMARY AND TEST FORECAST
cat("\nMODEL SUMMARY\n")
print(summary(best$model))

test_exog <- get_exog_forecast(train, H)
test_forecast <- forecast::forecast(best$model, h = H, xreg = test_exog)
test_mean <- as.numeric(test_forecast$mean)
test_lower <- as.numeric(test_forecast$lower[, 2])
test_upper <- as.numeric(test_forecast$upper[, 2])

results_df <- tibble(
  Date = test$ds,
  Actual = test$y,
  Forecast = test_mean,
  Lower_CI = test_lower,
  Upper_CI = test_upper,
  Error = test$y - test_mean,
  Error_pct = ifelse(test$y == 0, NA_real_,
                     (test$y - test_mean) / test$y * 100)
)
cat("\nFORECAST VS ACTUAL\n")
print(results_df)

# Refit the selected model using all available monthly observations.
final_model <- forecast::Arima(
  ts(monthly$y, frequency = 12),
  order = best$order,
  seasonal = list(order = best$seasonal_order[1:3], period = 12),
  xreg = get_exog_train(monthly),
  include.constant = TRUE,
  method = "ML"
)

future_exog <- if (USE_EXOG) {
  cbind(
    Profit = rep(mean(monthly$Profit, na.rm = TRUE), H),
    Discount = rep(mean(monthly$Discount, na.rm = TRUE), H)
  )
} else NULL

future_forecast <- forecast::forecast(final_model, h = H, xreg = future_exog)
future_dates <- seq(max(monthly$ds) %m+% months(1), by = "month", length.out = H)

future_df <- tibble(
  Date = future_dates,
  Forecast = as.numeric(future_forecast$mean),
  Lower_CI = as.numeric(future_forecast$lower[, 2]),
  Upper_CI = as.numeric(future_forecast$upper[, 2])
)
cat("\nFORECAST FOR NEXT", H, "MONTHS\n")
print(future_df)

# 6.9 VISUALIZATIONS

# Forecast vs actual on held-out test period
forecast_plot_data <- bind_rows(
  train %>% transmute(Date = ds, Value = y, Series = "Train (Historical)"),
  test %>% transmute(Date = ds, Value = y, Series = "Actual (Test)"),
  tibble(Date = test$ds, Value = test_mean, Series = "Forecast")
)

p_forecast_test <- plot_ly() %>%
  add_lines(data = train, x = ~ds, y = ~y, name = "Train (Historical)") %>%
  add_lines(data = test, x = ~ds, y = ~y, name = "Actual (Test)",
            line = list(color = "black", width = 3)) %>%
  add_lines(x = test$ds, y = test_mean, name = "Forecast",
            line = list(color = "#C73E1D", dash = "dash", width = 2)) %>%
  add_ribbons(x = test$ds, ymin = test_lower, ymax = test_upper,
              name = "95% Confidence Interval",
              fillcolor = "rgba(199,62,29,0.2)",
              line = list(color = "transparent")) %>%
  layout(
    title = paste0("Forecast vs Actual (Test Period) | MAPE: ",
                   round(best$mape, 2), "%"),
    xaxis = list(title = "Date"), yaxis = list(title = "Quantity (units)")
  )

# Residual diagnostics
residuals_best <- na.omit(as.numeric(residuals(best$model)))
residual_df <- tibble(
  Index = seq_along(residuals_best),
  Residual = residuals_best
)
p_residual_time <- plot_ly(
  residual_df, x = ~Index, y = ~Residual,
  type = "scatter", mode = "lines", name = "Residual"
) %>% layout(
  title = "Residuals Over Time",
  xaxis = list(title = "Observation"),
  yaxis = list(title = "Residual")
)
p_residual_hist <- plot_ly(
  x = residuals_best, type = "histogram", nbinsx = 20
) %>% layout(
  title = "Histogram of Residuals",
  xaxis = list(title = "Residual"),
  yaxis = list(title = "Frequency")
)

# Future forecast plot
future_plot <- plot_ly() %>%
  add_lines(data = monthly, x = ~ds, y = ~y,
            name = "Historical Data", line = list(color = "#2E86AB")) %>%
  add_ribbons(x = future_dates, ymin = future_df$Lower_CI,
              ymax = future_df$Upper_CI, name = "95% CI",
              fillcolor = "rgba(199,62,29,0.18)",
              line = list(color = "transparent")) %>%
  add_lines(x = c(max(monthly$ds), future_dates),
            y = c(tail(monthly$y, 1), future_df$Forecast),
            name = paste0("Future Forecast (", H, "M)"),
            line = list(color = "#C73E1D", dash = "dash", width = 3),
            mode = "lines+markers") %>%
  layout(
    title = paste0(H, "-Month Future Forecast"),
    xaxis = list(title = "Date"), yaxis = list(title = "Quantity (units)")
  )
future_plot

# Top-five model comparison
if (length(valid_models) > 0) {
  top5 <- model_table %>% slice_head(n = 5)
  p_model_mape <- plot_ly(top5, x = ~order, y = ~MAPE, type = "bar", name = "MAPE") %>%
    layout(title = "Top 5 Models - MAPE Comparison",
           xaxis = list(title = "Model order"), yaxis = list(title = "MAPE (%)"))
  p_model_aic <- plot_ly(top5, x = ~order, y = ~AIC, type = "bar", name = "AIC") %>%
    layout(title = "Top 5 Models - AIC Comparison",
           xaxis = list(title = "Model order"), yaxis = list(title = "AIC"))
}

# Error analysis
errors <- test$y - test_mean
error_pct <- ifelse(test$y == 0, NA_real_, errors / test$y * 100)
error_df <- tibble(Date = test$ds, Error = errors, Error_pct = error_pct)
print(error_df)

p_error <- plot_ly(error_df, x = ~Date, y = ~Error, type = "bar", name = "Absolute Error") %>%
  layout(title = "Forecast Absolute Error",
         xaxis = list(title = "Date"), yaxis = list(title = "Error (Actual - Forecast)"))
p_error_pct <- plot_ly(error_df, x = ~Date, y = ~Error_pct, type = "bar", name = "Percentage Error") %>%
  layout(title = "Forecast Percentage Error",
         xaxis = list(title = "Date"), yaxis = list(title = "Error (%)"))

cat("\nALL ANALYSIS AND FORECASTING STEPS COMPLETED.\n")



# ============================================================
# 7. FINAL INTERACTIVE DASHBOARD - ALL CHARTS TOGETHER
# ============================================================

chart_card <- function(chart, heading) {
  htmltools::tags$section(
    class = "chart-card",
    htmltools::tags$h2(heading),
    chart
  )
}

# Some charts are created conditionally. Model comparison charts are
# available whenever at least one SARIMA model fitted successfully.
dashboard_charts <- list(
  chart_card(p_quantity, "Quantity Sold by Category"),
  chart_card(p_revenue, "Revenue by Category"),
  chart_card(p_profit, "Profit by Category"),
  chart_card(p_subcat_sales, "Revenue by Sub-Category"),
  chart_card(p_subcat_profit, "Profit by Sub-Category"),
  chart_card(p_profit_box, "Profit Distribution by Sub-Category"),
  chart_card(p_time_trend, "Monthly Revenue and Profit"),
  chart_card(p_region_sales, "Revenue by Region"),
  chart_card(p_region_profit, "Profit by Region"),
  chart_card(p_segment, "Customer Segment Analysis"),
  chart_card(p_top_products, "Top Five Products"),
  chart_card(p_correlation, "Correlation Heatmap"),
  chart_card(p_rfm_segments, "RFM Customer Segments"),
  chart_card(p_rfm_heatmap, "RFM Behaviour Heatmap"),
  chart_card(p_monthly_quantity, "Historical Monthly Quantity"),
  chart_card(p_decomposition, "Time-Series Decomposition"),
  chart_card(p_forecast_test, "Forecast vs Actual - Test Period"),
  chart_card(future_plot, "Next Six Months Quantity Forecast"),
  chart_card(p_3d, "Interactive 3D Quantity Analysis"),
  chart_card(p_error, "Forecast Error"),
  chart_card(p_error_pct, "Forecast Percentage Error"),
  chart_card(p_residual_time, "Residuals Over Time"),
  chart_card(p_residual_hist, "Residual Distribution")
)

if (exists("p_model_mape")) {
  dashboard_charts <- append(
    dashboard_charts,
    list(chart_card(p_model_mape, "Top SARIMA Models - MAPE"))
  )
}
if (exists("p_model_aic")) {
  dashboard_charts <- append(
    dashboard_charts,
    list(chart_card(p_model_aic, "Top SARIMA Models - AIC"))
  )
}

dashboard <- htmltools::tagList(
  htmltools::tags$head(
    htmltools::tags$title("Monthly Sales Quantity Dashboard"),
    htmltools::tags$meta(
      name = "viewport",
      content = "width=device-width, initial-scale=1"
    ),
    htmltools::tags$style(htmltools::HTML("
      body {
        margin: 0;
        padding: 24px;
        font-family: Arial, sans-serif;
        background: #f4f5f7;
        color: #252525;
      }
      .dashboard-header {
        background: #7f1d1d;
        color: white;
        padding: 24px;
        border-radius: 14px;
        margin-bottom: 20px;
      }
      .dashboard-header h1 { margin: 0 0 8px 0; font-size: 28px; }
      .dashboard-header p { margin: 5px 0; }
      .metric-row {
        display: grid;
        grid-template-columns: repeat(4, minmax(140px, 1fr));
        gap: 14px;
        margin: 18px 0;
      }
      .metric {
        background: white;
        padding: 16px;
        border-radius: 12px;
        box-shadow: 0 2px 8px rgba(0,0,0,.06);
      }
      .metric strong {
        display: block;
        font-size: 22px;
        margin-top: 7px;
        color: #7f1d1d;
      }
      .dashboard-grid {
        display: grid;
        grid-template-columns: repeat(2, minmax(0, 1fr));
        gap: 18px;
        align-items: start;
      }
      .chart-card {
        min-width: 0;
        background: white;
        padding: 12px;
        border-radius: 12px;
        box-shadow: 0 2px 8px rgba(0,0,0,.06);
        overflow: hidden;
      }
      .chart-card h2 {
        font-size: 17px;
        margin: 8px 12px;
        color: #7f1d1d;
      }
      @media (max-width: 900px) {
        .dashboard-grid { grid-template-columns: 1fr; }
        .metric-row { grid-template-columns: repeat(2, minmax(130px, 1fr)); }
      }
    "))
  ),
  htmltools::tags$body(
    htmltools::tags$header(
      class = "dashboard-header",
      htmltools::tags$h1("Monthly Sales Quantity Dashboard"),
      htmltools::tags$p(paste0(
        "SARIMA forecasting | Category: ",
        ifelse(is.null(FILTER_CATEGORY), "All categories", FILTER_CATEGORY),
        " | Forecast horizon: ", H, " months"
      )),
      htmltools::tags$p(
        "Exploratory analysis, RFM segmentation, model evaluation and future forecasts."
      )
    ),
    htmltools::tags$div(
      class = "metric-row",
      htmltools::tags$div(
        class = "metric",
        "Test MAPE",
        htmltools::tags$strong(paste0(round(mape(test$y, test_mean), 2), "%"))
      ),
      htmltools::tags$div(
        class = "metric",
        "Test MAE",
        htmltools::tags$strong(round(mae(test$y, test_mean), 2))
      ),
      htmltools::tags$div(
        class = "metric",
        "Test RMSE",
        htmltools::tags$strong(round(rmse(test$y, test_mean), 2))
      ),
      htmltools::tags$div(
        class = "metric",
        "Forecast Horizon",
        htmltools::tags$strong(paste(H, "months"))
      )
    ),
    htmltools::tags$main(
      class = "dashboard-grid",
      dashboard_charts
    )
  )
)

dashboard_file <- "Sales_Quantity_Dashboard.html"
htmltools::save_html(
  dashboard,
  file = dashboard_file,
  libdir = "Sales_Quantity_Dashboard_files"
)

cat("\\nALL ANALYSIS AND FORECASTING STEPS COMPLETED.\\n")
cat("Dashboard saved at: ", normalizePath(dashboard_file), "\\n")
cat("Open the HTML file in Chrome to view all graphs together.\\n")

if (interactive()) {
  browseURL(normalizePath(dashboard_file))
}



# ============================================================
# PROJECT NOTES
# ============================================================
# Forecast target is monthly Quantity (units sold).
# The SARIMA model is selected using the held-out test-period MAPE.
# Future exogenous Profit and Discount values are approximated using
# their historical means. Treat the future forecast as an estimate.
# The dashboard contains the EDA, RFM, diagnostics, forecast and 3D charts.
