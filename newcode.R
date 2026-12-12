from pathlib import Path

code = r'''# ============================================================
# MONTHLY SALES FORECASTING USING TIME SERIES ANALYSIS
# Language: R
# Dataset columns: Date, ..., Total Amount
# Forecast target: monthly sales revenue (Total Amount)
# ============================================================

# 1. INSTALL AND LOAD REQUIRED PACKAGES

packages <- c("forecast", "ggplot2")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

library(forecast)
library(ggplot2)


# 2. LOAD DATASET

cat("Select your Sales Dataset.csv file\n")
file_path <- file.choose()

data <- read.csv(
  file_path,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

cat("\nDataset loaded successfully.\n")
cat("\nAvailable columns:\n")
print(names(data))


# 3. SELECT DATE AND SALES COLUMNS
# The supplied dataset uses Date and Total Amount.

date_col <- grep(
  "^Date$|order.?date|date",
  names(data),
  ignore.case = TRUE,
  value = TRUE
)[1]

sales_col <- grep(
  "^Total Amount$|^Sales$|revenue|amount",
  names(data),
  ignore.case = TRUE,
  value = TRUE
)[1]

if (is.na(date_col)) {
  stop("Could not find the Date column. Check the dataset headers.")
}

if (is.na(sales_col)) {
  stop("Could not find Total Amount/Sales column. Check the dataset headers.")
}

cat("\nDate column:", date_col)
cat("\nSales column:", sales_col, "\n")


# 4. DATA PREPROCESSING

date_values <- trimws(as.character(data[[date_col]]))

# Convert Excel serial dates or common text date formats.
if (all(grepl("^\\d+(\\.\\d+)?$", date_values))) {
  dates <- as.Date(
    as.numeric(date_values),
    origin = "1899-12-30"
  )
} else {
  dates <- as.Date(
    date_values,
    tryFormats = c(
      "%m/%d/%Y",
      "%Y-%m-%d",
      "%d/%m/%Y",
      "%d-%m-%Y",
      "%m-%d-%Y",
      "%m/%d/%Y %H:%M:%S",
      "%Y-%m-%d %H:%M:%S",
      "%d-%m-%Y %H:%M:%S"
    )
  )
}

# Remove currency symbols and commas before numeric conversion.
sales_text <- gsub(
  "[,₹$€£ ]",
  "",
  as.character(data[[sales_col]])
)
sales <- suppressWarnings(as.numeric(sales_text))

clean_data <- data.frame(
  Date = dates,
  Sales = sales
)

clean_data <- clean_data[
  complete.cases(clean_data) & is.finite(clean_data$Sales),
]

# Sales amounts should not be negative for this dataset.
clean_data <- clean_data[clean_data$Sales >= 0, ]

if (nrow(clean_data) == 0) {
  stop("No valid rows remain after date and sales cleaning.")
}

cat("\nNumber of valid transaction records:", nrow(clean_data), "\n")
cat("\nCleaned data preview:\n")
print(head(clean_data))


# 5. AGGREGATE TRANSACTIONS INTO MONTHLY SALES

clean_data$Month <- as.Date(
  format(clean_data$Date, "%Y-%m-01")
)

monthly_sales <- aggregate(
  Sales ~ Month,
  data = clean_data,
  FUN = sum
)

monthly_sales <- monthly_sales[order(monthly_sales$Month), ]

# Add missing calendar months between the first and last dates.
# These are set to zero; check that a missing month truly means no sales.
all_months <- seq(
  from = min(monthly_sales$Month),
  to = max(monthly_sales$Month),
  by = "month"
)

monthly_sales <- merge(
  data.frame(Month = all_months),
  monthly_sales,
  by = "Month",
  all.x = TRUE
)

monthly_sales$Sales[is.na(monthly_sales$Sales)] <- 0
monthly_sales <- monthly_sales[order(monthly_sales$Month), ]

cat("\nMonthly sales:\n")
print(monthly_sales)

write.csv(
  monthly_sales,
  file.path(dirname(file_path), "Monthly_Sales.csv"),
  row.names = FALSE
)


# 6. VISUALIZE HISTORICAL MONTHLY SALES

p1 <- ggplot(monthly_sales, aes(x = Month, y = Sales)) +
  geom_line() +
  geom_point() +
  labs(
    title = "Historical Monthly Sales Revenue",
    x = "Month",
    y = "Total Sales Amount"
  ) +
  theme_minimal()

print(p1)


# 7. CREATE THE TIME SERIES

n <- nrow(monthly_sales)

# A very short series cannot support a meaningful train/test comparison.
if (n < 8) {
  stop(
    "At least 8 monthly observations are required for this demonstration. ",
    "More data is recommended for reliable forecasting."
  )
}

start_year <- as.integer(format(monthly_sales$Month[1], "%Y"))
start_month <- as.integer(format(monthly_sales$Month[1], "%m"))

sales_ts <- ts(
  monthly_sales$Sales,
  start = c(start_year, start_month),
  frequency = 12
)

plot(
  sales_ts,
  main = "Monthly Sales Time Series",
  xlab = "Year",
  ylab = "Total Sales Amount"
)


# 8. SPLIT INTO TRAINING AND TESTING DATA

# Hold out up to 3 months for testing. With 13 observations,
# this gives 10 training months and 3 testing months.
h <- min(3, max(1, floor(n * 0.20)))

train_sales <- monthly_sales$Sales[1:(n - h)]
test_sales <- monthly_sales$Sales[(n - h + 1):n]

train_months <- monthly_sales$Month[1:(n - h)]
test_months <- monthly_sales$Month[(n - h + 1):n]

train_ts <- ts(
  train_sales,
  start = c(start_year, start_month),
  frequency = 12
)

cat("\nTraining observations:", length(train_sales))
cat("\nTesting observations:", length(test_sales), "\n")


# 9. FIT FORECASTING MODELS

predictions <- list()
fitted_models <- list()

# MODEL 1: ARIMA
# Seasonal ARIMA is disabled for a short training series.
model_arima <- auto.arima(
  train_ts,
  seasonal = FALSE,
  stepwise = TRUE,
  approximation = FALSE
)

fc_arima <- forecast(model_arima, h = h)
predictions$ARIMA <- as.numeric(fc_arima$mean)
fitted_models$ARIMA <- model_arima


# MODEL 2: ETS / EXPONENTIAL SMOOTHING
# Restrict this to a non-seasonal model because a short training
# series cannot estimate yearly seasonality reliably.
model_ets <- ets(
  train_ts,
  model = "ZZN"
)

fc_ets <- forecast(model_ets, h = h)
predictions$ETS <- as.numeric(fc_ets$mean)
fitted_models$ETS <- model_ets


# MODEL 3: SEASONAL NAIVE
# Requires at least one complete yearly cycle in the training data.
# With 13 total months and 3 test months, training has only 10 months,
# so this model is correctly skipped.
if (length(train_sales) >= 12) {
  model_snaive <- snaive(train_ts, h = h)
  predictions$Seasonal_Naive <- as.numeric(model_snaive$mean)
  fitted_models$Seasonal_Naive <- model_snaive
} else {
  cat(
    "\nSeasonal Naive skipped: at least 12 training months are needed.\n"
  )
}


# MODEL 4: LINEAR REGRESSION
# A trend-only regression avoids estimating month categories that
# may not all appear in a short training period.
regression_data <- data.frame(
  Sales = train_sales,
  Trend = seq_along(train_sales)
)

model_lm <- lm(Sales ~ Trend, data = regression_data)

future_regression <- data.frame(
  Trend = (length(train_sales) + 1):(length(train_sales) + h)
)

predictions$Linear_Regression <- as.numeric(
  predict(model_lm, newdata = future_regression)
)
fitted_models$Linear_Regression <- model_lm


# 10. EVALUATE MODEL PERFORMANCE

calculate_metrics <- function(actual, predicted) {
  mae <- mean(abs(actual - predicted))
  rmse <- sqrt(mean((actual - predicted)^2))

  nonzero <- actual != 0

  mape <- if (any(nonzero)) {
    mean(
      abs(
        (actual[nonzero] - predicted[nonzero]) /
          actual[nonzero]
      )
    ) * 100
  } else {
    NA_real_
  }

  c(MAE = mae, RMSE = rmse, MAPE = mape)
}

comparison <- do.call(
  rbind,
  lapply(names(predictions), function(model_name) {
    calculate_metrics(
      actual = test_sales,
      predicted = predictions[[model_name]]
    )
  })
)

comparison <- data.frame(
  Algorithm = rownames(comparison),
  comparison,
  row.names = NULL
)

cat("\nMODEL PERFORMANCE COMPARISON\n")
print(comparison)

write.csv(
  comparison,
  file.path(dirname(file_path), "Model_Comparison.csv"),
  row.names = FALSE
)


# 11. SELECT THE MODEL WITH THE LOWEST RMSE

best_index <- which.min(comparison$RMSE)
best_algorithm <- comparison$Algorithm[best_index]

cat("\nBest model based on test RMSE:", best_algorithm, "\n")


# 12. PLOT ACTUAL VS PREDICTED SALES

actual_test <- data.frame(
  Month = test_months,
  Sales = test_sales
)

predicted_test <- do.call(
  rbind,
  lapply(names(predictions), function(model_name) {
    data.frame(
      Month = test_months,
      Predicted = predictions[[model_name]],
      Algorithm = model_name
    )
  })
)

p2 <- ggplot() +
  geom_line(
    data = actual_test,
    aes(x = Month, y = Sales),
    color = "black",
    linewidth = 1
  ) +
  geom_point(
    data = actual_test,
    aes(x = Month, y = Sales),
    color = "black"
  ) +
  geom_line(
    data = predicted_test,
    aes(x = Month, y = Predicted, color = Algorithm),
    linewidth = 0.8
  ) +
  labs(
    title = "Actual vs Predicted Monthly Sales",
    x = "Month",
    y = "Total Sales Amount",
    color = "Algorithm"
  ) +
  theme_minimal()

print(p2)


# 13. REFIT THE SELECTED MODEL USING ALL AVAILABLE MONTHS
# Then forecast the next 12 months.

future_h <- 12

if (best_algorithm == "ARIMA") {
  final_model <- auto.arima(
    sales_ts,
    seasonal = FALSE,
    stepwise = TRUE,
    approximation = FALSE
  )

  final_fc <- forecast(final_model, h = future_h, level = 95)

  future_values <- as.numeric(final_fc$mean)
  lower_values <- as.numeric(final_fc$lower[, 1])
  upper_values <- as.numeric(final_fc$upper[, 1])

} else if (best_algorithm == "ETS") {
  final_model <- ets(sales_ts, model = "ZZN")
  final_fc <- forecast(final_model, h = future_h, level = 95)

  future_values <- as.numeric(final_fc$mean)
  lower_values <- as.numeric(final_fc$lower[, 1])
  upper_values <- as.numeric(final_fc$upper[, 1])

} else if (best_algorithm == "Seasonal_Naive") {
  final_model <- snaive(sales_ts, h = future_h)
  final_fc <- forecast(final_model, h = future_h, level = 95)

  future_values <- as.numeric(final_fc$mean)
  lower_values <- as.numeric(final_fc$lower[, 1])
  upper_values <- as.numeric(final_fc$upper[, 1])

} else {
  full_regression_data <- data.frame(
    Sales = monthly_sales$Sales,
    Trend = seq_len(n)
  )

  final_model <- lm(Sales ~ Trend, data = full_regression_data)

  future_regression <- data.frame(
    Trend = (n + 1):(n + future_h)
  )

  regression_fc <- predict(
    final_model,
    newdata = future_regression,
    interval = "prediction",
    level = 0.95
  )

  future_values <- regression_fc[, "fit"]
  lower_values <- regression_fc[, "lwr"]
  upper_values <- regression_fc[, "upr"]
}


# 14. CREATE THE NEXT 12 MONTHS FORECAST TABLE

future_months <- seq(
  from = max(monthly_sales$Month),
  by = "month",
  length.out = future_h + 1
)[-1]

# Revenue cannot be negative, so clip forecast and lower bounds at zero.
future_sales <- data.frame(
  Month = future_months,
  Predicted_Sales = round(pmax(0, future_values), 2),
  Lower_95 = round(pmax(0, lower_values), 2),
  Upper_95 = round(pmax(0, upper_values), 2)
)

cat("\nNEXT 12 MONTHS SALES FORECAST\n")
print(future_sales)

write.csv(
  future_sales,
  file.path(dirname(file_path), "Future_Sales_Forecast.csv"),
  row.names = FALSE
)


# 15. VISUALIZE THE FUTURE FORECAST

p3 <- ggplot() +
  geom_line(
    data = monthly_sales,
    aes(x = Month, y = Sales),
    color = "black"
  ) +
  geom_ribbon(
    data = future_sales,
    aes(x = Month, ymin = Lower_95, ymax = Upper_95),
    alpha = 0.2
  ) +
  geom_line(
    data = future_sales,
    aes(x = Month, y = Predicted_Sales),
    color = "blue",
    linewidth = 1
  ) +
  labs(
    title = paste(
      "12-Month Sales Forecast Using",
      best_algorithm
    ),
    x = "Month",
    y = "Total Sales Amount"
  ) +
  theme_minimal()

print(p3)


# 16. FINAL OUTPUT

cat("\n====================================\n")
cat("SALES FORECASTING COMPLETED!\n")
cat("====================================\n")
cat("\nForecast target: Total Amount (monthly revenue)")
cat("\nBest model based on test RMSE:", best_algorithm)
cat("\n\nFiles generated:")
cat("\n1. Monthly_Sales.csv")
cat("\n2. Model_Comparison.csv")
cat("\n3. Future_Sales_Forecast.csv")
cat("\n\nAll files are saved beside the original dataset.\n")
'''

path = Path("/mnt/data/Corrected_Monthly_Sales_Forecasting.R")
path.write_text(code, encoding="utf-8")
print(f"Created: {path}")
