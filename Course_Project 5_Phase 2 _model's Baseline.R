# CSC 8015 Data Mining & Predictive Analytics Spring 2025
# Course Project Phase II – Model’s Baseline
# Instructor: Faten Ali Alabbas
# Team Members: Hemamalini Dasari Gajendran, Varsha Puli

# Step 1: Install and load the necessary packages
if (!require("rpart")) install.packages("rpart", dependencies = TRUE)
if (!require("rpart.plot")) install.packages("rpart.plot", dependencies = TRUE)

library(rpart)
library(rpart.plot)

# Step 2: Load and Explore Your Dataset
data <- read.csv("sales.csv")
str(data)
summary(data)

# Step 3: Handle Missing Values and Convert Categorical Columns to Factors
if ("category" %in% colnames(data)) {
  data$category[is.na(data$category)] <- "Unknown"
  data$category <- as.factor(data$category)
} else {
  stop("The 'category' column does not exist in the dataset!")
}

if ("payment_method" %in% colnames(data)) {
  data$payment_method[is.na(data$payment_method)] <- "Unknown"
  data$payment_method <- as.factor(data$payment_method)
}

if ("status" %in% colnames(data)) {
  data$status[is.na(data$status)] <- "Unknown"
  data$status <- as.factor(data$status)
}

# Step 4: Train-Test Split (70% for training, 30% for testing)
set.seed(123)
sample_index <- sample(1:nrow(data), 0.7 * nrow(data))
train_data <- data[sample_index, ]
test_data <- data[-sample_index, ]

# Step 5: Build a Regression Model (Using rpart)
model <- rpart(total ~ qty_ordered + price + category + payment_method + status,
               data = train_data, method = "anova")

# Step 6: Evaluate the Model - Predict on Test Data
predictions <- predict(model, test_data)
mse <- mean((predictions - test_data$total)^2)
print(paste("Mean Squared Error:", mse))

# Step 7: Visualize the Decision Tree
rpart.plot(model)
