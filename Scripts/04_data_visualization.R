# ==========================================
# PHASE 6 - DATA VISUALIZATION
# ==========================================

# Load required package
library(ggplot2)

# Load cleaned retail dataset
retail_sales <- read.csv("Data/retail_sales_cleaned.csv")

# Load saved RFM results
rfm_table <- read.csv("Outputs/Reports/rfm_customer_segments.csv")

# Load customer lifecycle results
lifecycle_data <- read.csv("Outputs/Reports/customer_lifecycle_segments.csv")




# =====================================================
# PHASE 6 - DATA VISUALIZATION
# =====================================================

# Load required package
library(ggplot2)


# =====================================================
# CHART 1: RFM CUSTOMER SEGMENTS
# =====================================================

# Load saved RFM analysis results
rfm_table <- read.csv("Outputs/Reports/rfm_customer_segments.csv")

# Create a bar chart of customer segments
rfm_chart <- ggplot(
  rfm_table,
  aes(x = .data$Segment, fill = .data$Segment)
) +
  geom_bar() +
  labs(
    title = "Customer Distribution by RFM Segment",
    x = "Customer Segment",
    y = "Number of Customers"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none"
  )

# Display the chart
print(rfm_chart)

# Save the chart
ggsave(
  "Outputs/Charts/rfm_customer_segments.png",
  plot = rfm_chart,
  width = 9,
  height = 6,
  dpi = 300
)





# =====================================================
# CHART 2: CUSTOMER LIFECYCLE SEGMENTS
# =====================================================

# Load required package
library(ggplot2)

# Load saved customer lifecycle results
lifecycle_data <- read.csv(
  "Outputs/Reports/customer_lifecycle_segments.csv"
)

# Create a bar chart of customer lifecycle segments
lifecycle_chart <- ggplot(
  lifecycle_data,
  aes(x = .data$Customer_Type, fill = .data$Customer_Type)
) +
  geom_bar() +
  labs(
    title = "Customer Distribution by Lifecycle",
    x = "Customer Type",
    y = "Number of Customers"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 15, hjust = 1)
  )

# Display the chart
print(lifecycle_chart)

# Save the chart
ggsave(
  "Outputs/Charts/customer_lifecycle_segments.png",
  plot = lifecycle_chart,
  width = 9,
  height = 6,
  dpi = 300
)




# =====================================================
# CHART 2: CUSTOMER LIFECYCLE SEGMENTS
# =====================================================

# Create a bar chart of customer lifecycle segments
lifecycle_chart <- ggplot(
  lifecycle_data,
  aes(x = .data$Customer_Type, fill = .data$Customer_Type)
) +
  geom_bar() +
  labs(
    title = "Customer Distribution by Lifecycle",
    x = "Customer Type",
    y = "Number of Customers"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 15, hjust = 1)
  )

# Display the chart
print(lifecycle_chart)

# Save the chart
ggsave(
  "Outputs/Charts/customer_lifecycle_segments.png",
  plot = lifecycle_chart,
  width = 9,
  height = 6,
  dpi = 300
)




# =====================================================
# CHART 3: MONTHLY SALES TREND
# =====================================================

# Load cleaned retail sales data
monthly_data <- read.csv("Data/retail_sales_cleaned.csv")

# Convert InvoiceDate into date-time format
monthly_data$InvoiceDate <- as.POSIXct(
  monthly_data$InvoiceDate,
  format = "%Y-%m-%d %H:%M:%S"
)

# Create a Month column
monthly_data$Month <- format(
  monthly_data$InvoiceDate,
  "%Y-%m"
)

# Calculate monthly revenue
monthly_revenue <- aggregate(
  Quantity * UnitPrice ~ Month,
  data = monthly_data,
  FUN = sum
)

# Rename the revenue column
names(monthly_revenue)[2] <- "Revenue"

# Create a monthly revenue line chart
monthly_chart <- ggplot(
  monthly_revenue,
  aes(x = Month, y = Revenue, group = 1)
) +
  geom_line(linewidth = 1, color = "steelblue") +
  geom_point(size = 2, color = "darkblue") +
  labs(
    title = "Monthly Sales Trend",
    x = "Month",
    y = "Total Revenue (£)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Display the chart
print(monthly_chart)

# Save the chart
ggsave(
  "Outputs/Charts/monthly_sales_trend.png",
  plot = monthly_chart,
  width = 10,
  height = 6,
  dpi = 300
)




# =====================================================
# CHART 4: TOP 10 COUNTRIES BY REVENUE
# =====================================================

# Load cleaned retail sales data
country_data <- read.csv("Data/retail_sales_cleaned.csv")

# Calculate revenue for each country
country_revenue <- aggregate(
  Quantity * UnitPrice ~ Country,
  data = country_data,
  FUN = sum
)

# Rename the revenue column
names(country_revenue)[2] <- "Revenue"

# Sort countries by revenue
country_revenue <- country_revenue[
  order(country_revenue$Revenue, decreasing = TRUE),
]

# Select the top 10 countries
top_10_countries <- head(country_revenue, 10)

# Create a bar chart
country_chart <- ggplot(
  top_10_countries,
  aes(x = reorder(Country, Revenue), y = Revenue)
) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Top 10 Countries by Revenue",
    x = "Country",
    y = "Total Revenue (£)"
  ) +
  coord_flip() +
  theme_minimal()

# Display the chart
print(country_chart)

# Save the chart
ggsave(
  "Outputs/Charts/top_10_countries_by_revenue.png",
  plot = country_chart,
  width = 10,
  height = 7,
  dpi = 300
)





# =====================================================
# CHART 5: WEEKDAY VS WEEKEND REVENUE
# =====================================================

# Load cleaned retail sales data
weekday_data <- read.csv("Data/retail_sales_cleaned.csv")

# Convert InvoiceDate into date-time format
weekday_data$InvoiceDate <- as.POSIXct(
  weekday_data$InvoiceDate,
  format = "%Y-%m-%d %H:%M:%S"
)

# Identify weekday or weekend
weekday_data$Day_Type <- ifelse(
  weekdays(weekday_data$InvoiceDate) %in% c("Saturday", "Sunday"),
  "Weekend",
  "Weekday"
)

# Calculate revenue for weekdays and weekends
weekday_revenue <- aggregate(
  Quantity * UnitPrice ~ Day_Type,
  data = weekday_data,
  FUN = sum
)

# Rename the revenue column
names(weekday_revenue)[2] <- "Revenue"

# Create a bar chart
weekday_chart <- ggplot(
  weekday_revenue,
  aes(x = Day_Type, y = Revenue, fill = Day_Type)
) +
  geom_col() +
  labs(
    title = "Weekday vs Weekend Revenue",
    x = "Day Type",
    y = "Total Revenue (£)"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none"
  )

# Display the chart
print(weekday_chart)

# Save the chart
ggsave(
  "Outputs/Charts/weekday_vs_weekend_revenue.png",
  plot = weekday_chart,
  width = 9,
  height = 6,
  dpi = 300
)
