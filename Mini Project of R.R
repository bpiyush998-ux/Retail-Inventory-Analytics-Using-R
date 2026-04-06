# CSV
datacsv <- read.csv(file.choose(), header  = T)
head(datacsv)
tail(datacsv)

# Dplyr

library(dplyr)
select(datacsv, Product_Name, Category, Selling_Price, Profit)
filter(datacsv, Profit > 2000)
filter(datacsv, Category == "Clothing")
mutate(datacsv, High_Profit = Profit > 2000)
mutate(datacsv, Discounted_Price = Selling_Price * (1 - Discount_./100))

data <- datacsv

# Scatter Plot (Selling Price vs Profit)

plot(data$Selling_Price, data$Profit,
     main = "Price vs Profit",
     xlab = "Selling Price",
     ylab = "Profit",
     col = "darkgreen",
     pch = 18)

# Histogram (Stock Quantity)

hist(data$Stock_Quantity,
     main = "Stock Distribution",
     xlab = "Stock",
     col = "lightgreen")

# Bar Chart (Category Count)

barplot(table(data$Category),
        main = "Products by Category",
        col = c("red","blue","green"))

# Pie Chart (Supplier Share)

pie(table(data$Supplier),
    main = "Supplier Distribution")

# Line Chart (Units Sold)

plot(data$Units_Sold,
     type = "o",
     col = "blue",
     main = "Units Sold Trend")

# Descriptive Statistics

# Mean
mean(data$Selling_Price)
mean(data$Profit)

# Median
median(data$Selling_Price)

# Standard Deviation
sd(data$Profit)

# Variance
var(data$Profit)

# Min / Max
min(data$Selling_Price)
max(data$Selling_Price)

# Range
range(data$Selling_Price)

# Summary
summary(data)

# Quantiles
quantile(data$Profit)

str(datacsv)

# Hypothesis Testing 

# One Sample T-Test
t.test(datacsv$Profit, mu = 500)

# Two Sample T-Test
# Clothing vs Footwear
group1 <- datacsv$Profit[datacsv$Category == "Clothing"]
group2 <- datacsv$Profit[datacsv$Category == "Footwear"]

t.test(group1, group2)

# Paired T-test
table(datacsv$Category, datacsv$Supplier)
chisq.test(table(datacsv$Category, datacsv$Supplier))

# Normality Test 
shapiro.test(datacsv$Profit)

# Correlation Test
cor.test(datacsv$Selling_Price, datacsv$Profit)

# Linear Regression and Correlation Analyis

# Correlation
cor(datacsv$Selling_Price, datacsv$Profit)

# Linear Regression Model
model <- lm(Profit ~ Selling_Price, data = datacsv)

# Model Summary (VERY IMPORTANT)
summary(model)

# Prediction
new_data <- data.frame(Selling_Price = 100)
predict(model, new_data)

# Advanced Graphs (ggplot2)
library(ggplot2)

# Histogram

ggplot(data, aes(x = Profit)) +
  geom_histogram(binwidth = 100, fill = "blue", color = "black")

# Density Plot

ggplot(data, aes(x = Profit)) +
  geom_density(fill = "green", alpha = 0.5)

# Bar Plot

ggplot(data, aes(x = Category, y = Profit)) +
  geom_boxplot(fill = "orange")

# Scatter Plot + Regression

ggplot(data, aes(x = Selling_Price, y = Profit)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", color = "red")

# Data Preprocessing
colSums(is.na(data))
# Since there is no missing value we can't perform "Missing Value" Experiment

# Tranformation
datacsv$Profit_log <- log(datacsv$Profit + 1)

#Scaling
datacsv$Price_scaled <- scale(datacsv$Selling_Price)

# Printing of the data
print(datacsv)
