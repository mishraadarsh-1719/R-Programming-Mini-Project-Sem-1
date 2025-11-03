

# Load required libraries
library(ggplot2)
library(dplyr)
library(caTools)

# Step 1: Read the dataset
data <- read.csv("C:/Users/adars/Desktop/data_date.csv")

# Step 2: Check structure
str(data)
head(data)

# Step 3: Handle missing values (if any)
data <- na.omit(data)

# Step 4: Encode categorical variables
# Convert 'Status' to numeric (e.g., Good = 1, Moderate = 2, Poor = 3, etc.)
data$Status_num <- as.numeric(factor(data$Status))

# Step 5: Convert Date to proper format (optional)
data$Date <- as.Date(data$Date, format = "%Y-%m-%d")

# Step 6: Split dataset into train and test (80/20)
set.seed(123)
split <- sample.split(data$AQI.Value, SplitRatio = 0.8)
train <- subset(data, split == TRUE)
test  <- subset(data, split == FALSE)

# Step 7: Build Linear Regression Model
# Predict AQI.Value based on Status_num
model <- lm(AQI.Value ~ Status_num, data = train)

# Step 8: Model Summary
summary(model)

# Step 9: Make predictions
predictions <- predict(model, newdata = test)

# Step 10: Evaluate model performance
MAE <- mean(abs(predictions - test$AQI.Value))
MSE <- mean((predictions - test$AQI.Value)^2)
RMSE <- sqrt(MSE)

cat("Mean Absolute Error (MAE):", MAE, "\n")
cat("Root Mean Squared Error (RMSE):", RMSE, "\n")

# Step 11: Visualization
ggplot(train, aes(x = Status, y = AQI.Value, fill = Status)) +
  geom_boxplot() +
  labs(title = "Distribution of AQI by Air Quality Status",
       x = "Air Quality Category",
       y = "AQI Value") +
  theme_minimal()

