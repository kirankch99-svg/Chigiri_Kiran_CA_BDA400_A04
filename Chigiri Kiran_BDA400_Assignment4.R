# Load package
library(dplyr)

# Read dataset
sales <- read.csv("Assignment 4 - sales_data_dirty.csv",
                  stringsAsFactors = FALSE)

head(sales)

str(sales)

summary(sales)

colSums(is.na(sales))
sum(sales$Quantity < 0, na.rm = TRUE)

# Replace missing Quantity values with median

sales$Quantity[is.na(sales$Quantity)] <- median(sales$Quantity, na.rm = TRUE)

# Remove rows with negative Quantity

sum(duplicated(sales))

sales <- distinct(sales)

sum(duplicated(sales))

table(sales$Product)






sales <- sales[sales$Quantity >= 0, ]

# Check results

colSums(is.na(sales))
sum(sales$Quantity < 0, na.rm = TRUE)

# Create TotalSales column
sales$TotalSales <- sales$Quantity * sales$Price

head(sales)
summary(sales$TotalSales)

# Product-wise total sales

library(dplyr)

product_sales <- sales %>%
  group_by(Product) %>%
  summarise(Total_Sales = sum(TotalSales))

product_sales

library(ggplot2)

ggplot(product_sales,
       aes(x = Product,
           y = Total_Sales,
           fill = Product)) +
  geom_bar(stat = "identity") +
  labs(title = "Total Sales by Product",
       x = "Product",
       y = "Sales") +
  theme_minimal()

# Customer-wise sales analysis

customer_sales <- sales %>%
  group_by(Customer) %>%
  summarise(Total_Sales = sum(TotalSales))

customer_sales

ggplot(customer_sales,
       aes(x = Customer,
           y = Total_Sales,
           fill = Customer)) +
  geom_bar(stat = "identity") +
  labs(title = "Total Sales by Customer",
       x = "Customer",
       y = "Sales") +
  theme_minimal()

ggsave("customer_sales_bar_chart.png",
       width = 8,
       height = 6)


ggplot(product_sales,
       aes(x = Product,
           y = Total_Sales,
           fill = Product)) +
  geom_bar(stat = "identity") +
  labs(title = "Total Sales by Product",
       x = "Product",
       y = "Sales") +
  theme_minimal()

ggsave("product_sales_bar_chart.png",
       width = 8,
       height = 6)

product_sales %>%
  arrange(desc(Total_Sales))

sales <- sales[sales$Product != "", ]

product_sales <- sales %>%
  group_by(Product) %>%
  summarise(Total_Sales = sum(TotalSales))

customer_sales %>%
  arrange(desc(Total_Sales))

write.csv(sales,
          "cleaned_sales_data.csv",
          row.names = FALSE)