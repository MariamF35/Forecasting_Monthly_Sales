# ============================================================
# PART 2: MONTHLY SALES QUANTITY FORECASTING
# Dataset: Sample - Superstore.csv
# Language: R
# All Visualizations in One Dashboard
# ============================================================

# 1. Install and load packages -------------------------------

packages <- c("tidyverse", "lubridate", "forecast",
              "randomForest", "caret", "Metrics",
              "corrplot", "zoo", "patchwork")

new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]

if (length(new_packages) > 0) {
  install.packages(new_packages)
}

invisible(lapply(packages, library, character.only = TRUE))


# 2. Load dataset --------------------------------------------

df <- read.csv("Sample - Superstore.csv",
               fileEncoding = "windows-1252",
               stringsAsFactors = FALSE)

names(df) <- make.names(names(df))

df$Order.Date <- as.Date(df$Order.Date,
                         format = "%m/%d/%Y")


# 3. Basic data checks ---------------------------------------

cat("Rows and columns:", dim(df), "\n")

str(df)
summary(df)

cat("Missing values:\n")
print(colSums(is.na(df)))

cat("Duplicate records:", sum(duplicated(df)), "\n")


# Remove duplicate records

df <- df[!duplicated(df), ]


# Remove missing dates and invalid quantities

df <- df %>%
  filter(!is.na(Order.Date),
         !is.na(Quantity),
         Quantity >= 0)


# 4. Aggregate data to monthly quantity ----------------------

monthly <- df %>%
  mutate(Month = floor_date(Order.Date, unit = "month")) %>%
  group_by(Month) %>%
  summarise(
    Quantity = sum(Quantity, na.rm = TRUE),
    Sales = sum(Sales, na.rm = TRUE),
    Profit = sum(Profit, na.rm = TRUE),
    Mean_Discount = mean(Discount, na.rm = TRUE),
    Orders = n_distinct(Order.ID),
    Products = n_distinct(Product.ID),
    .groups = "drop"
  ) %>%
  arrange(Month)


# Complete missing calendar months

all_months <- tibble(
  Month = seq(min(monthly$Month),
              max(monthly$Month),
              by = "month")
)

monthly <- all_months %>%
  left_join(monthly, by = "Month") %>%
  mutate(
    across(c(Quantity, Sales, Profit, Orders, Products),
           ~replace_na(., 0)),
    Mean_Discount = replace_na(Mean_Discount, 0)
  ) %>%
  arrange(Month)


# Display monthly data

print(monthly)

cat("Number of monthly observations:",
    nrow(monthly), "\n")


# 5. Create time series --------------------------------------

quantity_ts <- ts(
  monthly$Quantity,
  start = c(year(min(monthly$Month)),
            month(min(monthly$Month))),
  frequency = 12
)


# 6. Create all visualizations -------------------------------

# Graph 1: Monthly Sales Quantity

p1 <- ggplot(monthly,
             aes(x = Month, y = Quantity)) +
  geom_line(color = "blue", linewidth = 1) +
  geom_point(color = "red") +
  labs(
    title = "Monthly Sales Quantity",
    x = "Month",
    y = "Units Sold"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5,
                                  face = "bold"))


# Graph 2: Year-wise Monthly Sales Pattern

p2 <- monthly %>%
  mutate(
    Year = year(Month),
    Month_Name = month(Month, label = TRUE)
  ) %>%
  ggplot(aes(x = Month_Name,
             y = Quantity,
             group = Year,
             colour = factor(Year))) +
  geom_line(linewidth = 1) +
  geom_point() +
  labs(
    title = "Year-wise Monthly Sales",
    x = "Month",
    y = "Units Sold",
    colour = "Year"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5,
                                  face = "bold"))


# Graph 3: Monthly Quantity Distribution

p3 <- ggplot(
  monthly,
  aes(x = factor(month(Month, label = TRUE)),
      y = Quantity)
) +
  geom_boxplot(fill = "skyblue",
               color = "darkblue") +
  labs(
    title = "Monthly Quantity Distribution",
    x = "Calendar Month",
    y = "Units Sold"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5,
                                  face = "bold"))


# Graph 4: Time Series Plot

p4 <- autoplot(quantity_ts) +
  labs(
    title = "Monthly Quantity Time Series",
    x = "Year",
    y = "Quantity"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5,
                                  face = "bold"))


# 7. Display all graphs in ONE screen ------------------------

dashboard <- (p1 | p2) / (p3 | p4) +
  plot_annotation(
    title = "MONTHLY SALES QUANTITY ANALYSIS DASHBOARD",
    theme = theme(
      plot.title = element_text(
        size = 18,
        face = "bold",
        hjust = 0.5
      )
    )
  )

print(dashboard)


# 8. Time Series Decomposition -------------------------------

if (length(quantity_ts) >= 24) {

  decomposition <- decompose(quantity_ts,
                             type = "additive")

  plot(decomposition,
       main = "Time Series Decomposition")

} else {
  cat("Not enough observations for decomposition.\n")
}


# 9. Save dashboard as image ----------------------------------

ggsave(
  "Monthly_Sales_Dashboard.png",
  plot = dashboard,
  width = 14,
  height = 10,
  dpi = 300
)

cat("Dashboard saved successfully!\n")

# ============================================================
# END OF PROGRAM
# ============================================================
