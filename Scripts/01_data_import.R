# ==========================================
# PHASE 2 - TASK 1: IMPORT DATASET
# ==========================================

# Import the CSV dataset
retail_data <- read.csv("Data/online.retails.csv")

# Display the first 6 rows
head(retail_data)



# ==========================================
# PHASE 2 - TASK 2: CHECK DATASET DIMENSIONS
# ==========================================

# Display the total number of rows and columns
dim(retail_data)



# ==========================================
# PHASE 2 - TASK 3: CHECK COLUMN NAMES
# ==========================================

# Display all column names in the dataset
colnames(retail_data)



# ==========================================
# PHASE 2 - TASK 4: CHECK DATA TYPES
# ==========================================

# Display the data type of every column
str(retail_data)




# ==========================================
# PHASE 2 - TASK 5: CHECK LAST SIX RECORDS
# ==========================================

# Display the last 6 records of the dataset
tail(retail_data)



# ==========================================
# PHASE 2 - TASK 6: SUMMARY OF THE DATASET
# ==========================================

# Display a statistical summary of all columns
summary(retail_data)



# ==========================================
# PHASE 3 - TASK 1: CHECK MISSING VALUES
# ==========================================

# Count missing values in each column
colSums(is.na(retail_data))



# ==========================================
# PHASE 3 - TASK 2: MISSING VALUE PERCENTAGE
# ==========================================

# Calculate and display missing-value percentage for each column
print(colSums(is.na(retail_data)) / nrow(retail_data) * 100)



# ==========================================
# PHASE 3 - TASK 3: CHECK BLANK DESCRIPTIONS
# ==========================================

# Count empty product descriptions without using text conversion
sum(!is.na(retail_data$Description) & !nzchar(retail_data$Description))



# ==========================================
# PHASE 3 - TASK 4: CHECK DUPLICATE RECORDS
# ==========================================

# Count the number of duplicate rows
sum(duplicated(retail_data))




# ==========================================
# PHASE 3 - TASK 5: REMOVE DUPLICATE RECORDS
# ==========================================

# Remove duplicate rows
retail_data <- unique(retail_data)

# Display remaining rows
nrow(retail_data)




# ==========================================
# PHASE 3 - TASK 6: VERIFY DUPLICATE REMOVAL
# ==========================================

# Check whether any duplicate rows remain
sum(duplicated(retail_data))




# ==========================================
# PHASE 3 - TASK 7: CHECK CANCELLED TRANSACTIONS
# ==========================================

# Count invoice numbers beginning with C
sum(grepl("^C", retail_data$InvoiceNo))




# ==========================================
# PHASE 3 - TASK 8: INSPECT CANCELLED TRANSACTIONS
# ==========================================

# Display the first 6 cancelled transaction records
head(retail_data[grepl("^C", retail_data$InvoiceNo), ])




# ==========================================
# PHASE 3 - TASK 9: CHECK NEGATIVE QUANTITIES
# ==========================================

# Count records with negative quantities
sum(retail_data$Quantity < 0)



# ==========================================
# PHASE 3 - TASK 10: CHECK NEGATIVE UNIT PRICES
# ==========================================

# Count records with negative unit prices
sum(retail_data$UnitPrice < 0)



# ==========================================
# PHASE 3 - TASK 11: INSPECT NEGATIVE UNIT PRICES
# ==========================================

# Display records with negative unit prices
retail_data[retail_data$UnitPrice < 0, ]




# ==========================================
# PHASE 3 - TASK 12: CHECK ZERO UNIT PRICES
# ==========================================

# Count records with zero unit prices
sum(retail_data$UnitPrice == 0)



# ==========================================
# PHASE 3 - TASK 13: INSPECT ZERO UNIT PRICES
# ==========================================

# Display the first 10 records with zero unit prices
head(retail_data[retail_data$UnitPrice == 0, ], 10)



# ==========================================
# PHASE 3 - TASK 14: CHECK POSITIVE UNIT PRICES
# ==========================================

# Count records with positive unit prices
sum(retail_data$UnitPrice > 0)




# ==========================================
# PHASE 3 - TASK 15: CONVERT INVOICE DATE
# ==========================================

# Convert InvoiceDate from character to date-time format
retail_data$InvoiceDate <- as.POSIXct(
  retail_data$InvoiceDate,
  format = "%d-%m-%Y %H:%M"
)

# Display the updated data type of InvoiceDate
class(retail_data$InvoiceDate)



# Display the first 5 invoice dates
head(retail_data$InvoiceDate, 5)


# Convert InvoiceDate from character to date-time format
retail_data$InvoiceDate <- as.POSIXct(
  retail_data$InvoiceDate,
  format = "%d-%m-%Y %H:%M"
)

# Verify the updated data type
class(retail_data$InvoiceDate)

# Convert the first invoice date as a test
test_date <- as.POSIXct(
  "01-12-2010 08:26",
  format = "%d-%m-%Y %H:%M"
)

# Check the converted value and its data type
print(test_date)
class(test_date)

test_date <- as.POSIXct("01-12-2010 08:26", format = "%d-%m-%Y %H:%M")
# Check the converted date
print(test_date)

# Check its data type
class(test_date)

# Convert the complete InvoiceDate column
retail_data$InvoiceDate <- as.POSIXct(
  retail_data$InvoiceDate,
  format = "%d-%m-%Y %H:%M"
)

# Verify the data type
class(retail_data$InvoiceDate)



# ==========================================
# PHASE 3 - TASK 16: VERIFY DATE CONVERSION
# ==========================================

# Count missing values in InvoiceDate
sum(is.na(retail_data$InvoiceDate))


# ==========================================
# PHASE 3 - TASK 17: CHECK DATE RANGE
# ==========================================

# Find the earliest invoice date
min(retail_data$InvoiceDate)

# Find the latest invoice date
max(retail_data$InvoiceDate)

# Find the earliest invoice date
min(retail_data$InvoiceDate)

# ==========================================
# PHASE 3 - TASK 18: RECHECK MISSING VALUES
# ==========================================

# Count missing values in each column after cleaning
colSums(is.na(retail_data))

# ==========================================
# PHASE 3 - TASK 19: UPDATED CUSTOMERID MISSING PERCENTAGE
# ==========================================

# Calculate percentage of missing CustomerIDs
print(sum(is.na(retail_data$CustomerID)) / nrow(retail_data) * 100)


# ==========================================
# PHASE 3 - TASK 20: COUNT UNIQUE CUSTOMERS
# ==========================================

# Count distinct non-missing CustomerIDs
length(unique(na.omit(retail_data$CustomerID)))


# ==========================================
# PHASE 3 - TASK 21: COUNT UNIQUE PRODUCTS
# ==========================================

# Count distinct product codes
length(unique(retail_data$StockCode))


# ==========================================
# PHASE 3 - TASK 22: COUNT UNIQUE COUNTRIES
# ==========================================

# Count distinct countries
length(unique(retail_data$Country))


# ==========================================
# PHASE 3 - TASK 23: COUNT UNIQUE INVOICES
# ==========================================

# Count distinct invoice numbers
length(unique(retail_data$InvoiceNo))


# ==========================================
# PHASE 3 - TASK 24: COUNT UNIQUE DESCRIPTIONS
# ==========================================

# Count distinct product descriptions
length(unique(retail_data$Description))


# ==========================================
# PHASE 3 - TASK 25: RECHECK BLANK DESCRIPTIONS
# ==========================================

# Count empty product descriptions
sum(!is.na(retail_data$Description) & !nzchar(retail_data$Description))



# ==========================================
# PHASE 3 - TASK 26: RECHECK NEGATIVE QUANTITIES
# ==========================================

# Count records with negative quantities
sum(retail_data$Quantity < 0)




# ==========================================
# PHASE 3 - TASK 27: RECHECK CANCELLED TRANSACTIONS
# ==========================================

# Count records with invoice numbers beginning with C
sum(grepl("^C", retail_data$InvoiceNo))





# ==========================================
# PHASE 3 - TASK 28: RECHECK NEGATIVE UNIT PRICES
# ==========================================

# Count records with negative unit prices
sum(retail_data$UnitPrice < 0)




# ==========================================
# PHASE 3 - TASK 29: INSPECT CANCELLED QUANTITIES
# ==========================================

# Count cancelled records with positive quantities
sum(grepl("^C", retail_data$InvoiceNo) & retail_data$Quantity > 0)

# Count cancelled records with negative quantities
sum(grepl("^C", retail_data$InvoiceNo) & retail_data$Quantity < 0)




# Count cancelled records with positive quantities
sum(grepl("^C", retail_data$InvoiceNo) & retail_data$Quantity > 0)




# ==========================================
# PHASE 3 - TASK 30: NON-CANCELLED NEGATIVE QUANTITIES
# ==========================================

# Count negative-quantity records without a C invoice prefix
sum(!grepl("^C", retail_data$InvoiceNo) & retail_data$Quantity < 0)



# ==========================================
# PHASE 3 - TASK 31: INSPECT OTHER NEGATIVE QUANTITIES
# ==========================================

# Display the first 10 negative-quantity records without C prefix
head(
  retail_data[!grepl("^C", retail_data$InvoiceNo) &
                retail_data$Quantity < 0, ],
  10
)




# ==========================================
# PHASE 3 - TASK 32: CHECK ZERO-PRICE NEGATIVE QUANTITIES
# ==========================================

# Count non-cancelled negative-quantity records with zero prices
sum(
  !grepl("^C", retail_data$InvoiceNo) &
    retail_data$Quantity < 0 &
    retail_data$UnitPrice == 0
)




# ==========================================
# PHASE 3 - TASK 33: CHECK MISSING CUSTOMERIDs
# ==========================================

# Count non-cancelled negative-quantity records with missing CustomerIDs
sum(
  !grepl("^C", retail_data$InvoiceNo) &
    retail_data$Quantity < 0 &
    is.na(retail_data$CustomerID)
)




# ==========================================
# PHASE 3 - TASK 34: CHECK POSITIVE QUANTITIES WITH ZERO PRICES
# ==========================================

# Count records with positive quantities and zero unit prices
sum(retail_data$Quantity > 0 & retail_data$UnitPrice == 0)




# ==========================================
# PHASE 3 - TASK 35: INSPECT POSITIVE QUANTITY ZERO-PRICE RECORDS
# ==========================================

# Display the first 10 records with positive quantities and zero prices
head(
  retail_data[retail_data$Quantity > 0 &
                retail_data$UnitPrice == 0, ],
  10
)



# ==========================================
# PHASE 3 - TASK 36: CHECK MISSING CUSTOMERIDs
# ==========================================

# Count positive-quantity zero-price records with missing CustomerIDs
sum(
  retail_data$Quantity > 0 &
    retail_data$UnitPrice == 0 &
    is.na(retail_data$CustomerID)
)


# ==========================================
# PHASE 3 - TASK 37: CREATE CLEANED SALES DATASET
# ==========================================

# Keep only normal sales transactions
retail_sales <- retail_data[
  !grepl("^C", retail_data$InvoiceNo) &
    retail_data$Quantity > 0 &
    retail_data$UnitPrice > 0,
]
# Check whether the cleaned sales dataset was created
exists("retail_sales")




# ==========================================
# PHASE 3 - TASK 38: SAVE CLEANED DATASET
# ==========================================

# Save the cleaned sales dataset inside the Data folder
write.csv(
  retail_sales,
  "Data/retail_sales_cleaned.csv",
  row.names = FALSE
)


# Check whether the cleaned CSV file was saved
file.exists("Data/retail_sales_cleaned.csv")

