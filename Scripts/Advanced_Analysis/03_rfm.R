# ==========================================
# PHASE 5 - TASK 1: RFM CUSTOMER SEGMENTATION
# ==========================================

# Import the cleaned retail sales dataset
retail_sales <- read.csv("Data/retail_sales_cleaned.csv")

# Display the first six rows
head(retail_sales)


# Step 2: Find the latest transaction date
reference_date <- max(retail_sales$InvoiceDate)

# Display the reference date
print(reference_date)

reference_date <- max(retail_sales$InvoiceDate)
# Display the latest transaction date
print(reference_date)






# Step 3: Calculate the last purchase date for each customer
customer_last_purchase <- aggregate(
  InvoiceDate ~ CustomerID,
  data = retail_sales,
  FUN = max
)

# Calculate Recency in days
customer_last_purchase$Recency <- as.numeric(
  difftime(
    reference_date,
    customer_last_purchase$InvoiceDate,
    units = "days"
  )
)

# Display the first six customers and their Recency
head(customer_last_purchase)


# Find the latest purchase date for each customer
customer_last_purchase <- aggregate(
  InvoiceDate ~ CustomerID,
  data = retail_sales,
  FUN = max
)
# Calculate the number of days since each customer's last purchase
customer_last_purchase$Recency <- as.numeric(
  difftime(
    reference_date,
    customer_last_purchase$InvoiceDate,
    units = "days"
  )
)

# Display the first six customers with their Recency
head(customer_last_purchase)

# Calculate Recency in days for each customer
customer_last_purchase$Recency <- as.numeric(
  difftime(
    reference_date,
    customer_last_purchase$InvoiceDate,
    units = "days"
  )
)
# Display the first six customers with their Recency
head(customer_last_purchase)




# Step 5: Count the number of unique orders for each customer
customer_frequency <- aggregate(
  InvoiceNo ~ CustomerID,
  data = retail_sales,
  FUN = function(x) length(unique(x))
)

# Rename the InvoiceNo column to Frequency
names(customer_frequency)[2] <- "Frequency"

# Display the first six customers
head(customer_frequency)


# Calculate the number of unique orders for each customer
customer_frequency <- aggregate(
  InvoiceNo ~ CustomerID,
  data = unique(retail_sales[c("CustomerID", "InvoiceNo")]),
  FUN = length
)

customer_frequency <- aggregate(InvoiceNo ~ CustomerID, data = unique(retail_sales[c("CustomerID", "InvoiceNo")]), FUN = length)

head(customer_frequency)
# Calculate the number of unique orders for each customer
customer_frequency <- aggregate(InvoiceNo ~ CustomerID, data = unique(retail_sales[c("CustomerID", "InvoiceNo")]), FUN = length)



# Calculate the number of unique orders for each customer
customer_frequency <- aggregate(InvoiceNo ~ CustomerID, data = unique(retail_sales[c("CustomerID", "InvoiceNo")]), FUN = length)



# Step 7: Calculate total spending for each customer
customer_monetary <- aggregate(Quantity * UnitPrice ~ CustomerID, data = retail_sales, FUN = sum)



# Step 8: Combine Recency, Frequency and Monetary into one table
rfm_table <- merge(merge(customer_last_purchase[, c("CustomerID", "Recency")], customer_frequency, by = "CustomerID"), customer_monetary, by = "CustomerID")


# Display the first six customers in the RFM table
head(rfm_table)


# Step 9: Rename columns for easier understanding
names(rfm_table)[3:4] <- c("Frequency", "Monetary")


# =====================================================
# PHASE 5 - TASK 2: CUSTOMER LIFECYCLE SEGMENTATION
# =====================================================

# Step 1: Classify customers based on Recency and Frequency
rfm_table$Customer_Type <- ifelse(
  rfm_table$Recency <= 30 & rfm_table$Frequency >= 5, "Active Loyal",
  ifelse(
    rfm_table$Recency <= 30, "Recent Customers",
    ifelse(
      rfm_table$Recency <= 90, "Needs Attention",
      "Inactive Customers"
    )
  )
)

# Step 2: Count customers in each customer type
table(rfm_table$Customer_Type)

# Step 3: Calculate average spending for each customer type
aggregate(
  Monetary ~ Customer_Type,
  data = rfm_table,
  FUN = mean
)

# Step 4: Save customer lifecycle segmentation
write.csv(
  rfm_table,
  "Outputs/Reports/customer_lifecycle_segments.csv",
  row.names = FALSE
)


# =====================================================
# PHASE 5 - TASK 3: CUSTOMER PURCHASE BEHAVIOUR
# =====================================================

# Step 1: Keep unique customer orders
customer_orders <- unique(
  retail_sales[c("CustomerID", "InvoiceNo", "InvoiceDate")]
)

# Step 2: Remove records without CustomerID
customer_orders <- customer_orders[
  !is.na(customer_orders$CustomerID),
]

# Step 3: Sort customer orders by date
customer_orders <- customer_orders[
  order(customer_orders$CustomerID, customer_orders$InvoiceDate),
]

# Step 4: Group purchase dates by customer
purchase_dates <- split(
  customer_orders$InvoiceDate,
  customer_orders$CustomerID
)

# Step 5: Calculate the average days between purchases
average_purchase_gap <- sapply(
  purchase_dates,
  function(dates) {
    dates <- sort(unique(dates))
    
    if (length(dates) < 2) {
      return(NA)
    }
    
    mean(as.numeric(diff(dates), units = "days"))
  }
)

# Step 6: Count orders for each customer
customer_order_count <- sapply(
  purchase_dates,
  function(dates) length(unique(dates))
)

# Step 7: Create the customer purchase behaviour table
purchase_behaviour <- data.frame(
  CustomerID = names(average_purchase_gap),
  Total_Orders = as.numeric(customer_order_count),
  Average_Days_Between_Purchases = as.numeric(average_purchase_gap)
)

# Step 8: Display the first six customers
head(purchase_behaviour)

# Step 9: Find the average time between purchases
mean(
  purchase_behaviour$Average_Days_Between_Purchases,
  na.rm = TRUE
)

# Step 10: Save purchase behaviour analysis
write.csv(
  purchase_behaviour,
  "Outputs/Reports/customer_purchase_behaviour.csv",
  row.names = FALSE
)


# =====================================================
# PHASE 5 - TASK 4: PRODUCT ASSOCIATION ANALYSIS
# =====================================================

# Step 1: Keep unique products in each invoice
invoice_products <- unique(
  retail_sales[c("InvoiceNo", "StockCode")]
)

# Step 2: Count how many invoices contain each product
product_order_count <- sort(
  table(invoice_products$StockCode),
  decreasing = TRUE
)

# Step 3: Select the 20 most frequently purchased products
top_products <- names(product_order_count)[
  1:min(20, length(product_order_count))
]

# Step 4: Keep only invoices containing these products
top_invoice_products <- invoice_products[
  invoice_products$StockCode %in% top_products,
]

# Step 5: Group products by invoice
product_baskets <- split(
  top_invoice_products$StockCode,
  top_invoice_products$InvoiceNo
)

# Step 6: Find product pairs purchased together
product_pairs <- lapply(
  product_baskets,
  function(products) {
    products <- sort(unique(products))
    
    if (length(products) < 2) {
      return(NULL)
    }
    
    as.data.frame(t(combn(products, 2)))
  }
)

# Step 7: Combine all product pairs
product_pairs <- do.call(rbind, product_pairs)

# Step 8: Count how often each pair was purchased together
pair_counts <- as.data.frame(
  table(product_pairs)
)

# Step 9: Rename the columns
names(pair_counts) <- c(
  "Product_1",
  "Product_2",
  "Invoices_Bought_Together"
)

# Step 10: Sort pairs by purchase frequency
pair_counts <- pair_counts[
  order(pair_counts$Invoices_Bought_Together, decreasing = TRUE),
]

# Step 11: Display the top 10 product pairs
head(pair_counts, 10)

# Step 12: Save product association results
write.csv(
  pair_counts,
  "Outputs/Reports/product_association_analysis.csv",
  row.names = FALSE
)


# =====================================================
# PHASE 5 - TASK 5: CUSTOMER LIFETIME VALUE (CLV)
# =====================================================

# Step 1: Calculate total revenue for each customer
customer_revenue <- aggregate(
  Quantity * UnitPrice ~ CustomerID,
  data = retail_sales,
  FUN = sum
)

# Step 2: Rename the revenue column
names(customer_revenue)[2] <- "Historical_CLV"

# Step 3: Count unique orders for each customer
customer_orders_count <- aggregate(
  InvoiceNo ~ CustomerID,
  data = unique(retail_sales[c("CustomerID", "InvoiceNo")]),
  FUN = length
)

# Step 4: Rename the order count column
names(customer_orders_count)[2] <- "Total_Orders"

# Step 5: Combine customer revenue and order count
customer_clv <- merge(
  customer_revenue,
  customer_orders_count,
  by = "CustomerID"
)

# Step 6: Calculate average spending per order
customer_clv$Average_Order_Value <-
  customer_clv$Historical_CLV / customer_clv$Total_Orders

# Step 7: Sort customers by historical lifetime value
customer_clv <- customer_clv[
  order(customer_clv$Historical_CLV, decreasing = TRUE),
]

# Step 8: Display the top 10 customers by lifetime value
head(customer_clv, 10)

# Step 9: Calculate average historical CLV
mean(customer_clv$Historical_CLV)

# Step 10: Save customer lifetime value analysis
write.csv(
  customer_clv,
  "Outputs/Reports/customer_lifetime_value.csv",
  row.names = FALSE
)


# =====================================================
# PHASE 5 - ADVANCED ANALYSIS COMPLETED
# =====================================================


