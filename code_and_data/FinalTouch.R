
# Columns used to build model
selected_columns <- c("SalePrice", "OverallQual3", "GarageCars_transformed", "GarageType2", "YearBuilt", "Fireplaces", "X2ndFlrSF", "BsmtFinSF1", "Neighborhood", "GrLivArea", "OverallCond", "TotalPorchSF", "Bathrooms")
# This is the important columns of the test dataset.
selected_columns2 <- c("OverallQual3", "GarageCars_transformed", "GarageType2", "YearBuilt", "Fireplaces", "X2ndFlrSF", "BsmtFinSF1", "Neighborhood", "GrLivArea", "OverallCond", "TotalPorchSF", "Bathrooms")

# Create a new data frame with selected columns

#We subtract one from the training dataset so that they have equal rows, else R will not work
train <- df[1:(nrow(df) - 1), selected_columns]

test <- dt[selected_columns2]

Final_Model <- lm(train$SalePrice ~ train$OverallQual3*train$GarageCars_transformed + train$GarageCars_transformed*train$GarageType2 + train$YearBuilt + train$Fireplaces + train$X2ndFlrSF + train$BsmtFinSF1 + train$Neighborhood + train$GrLivArea*train$OverallCond + train$TotalPorchSF + train$Bathrooms)
summary(Test_Model)

predictions <- predict(Final_Model, newdata = test, na.action = NULL)  

dt$SalePricePrediction <- predictions

par(mfrow = c(1, 2))
hist(dt$SalePricePrediction)
hist(df$SalePrice)

# Extract SalePrice and SalePricePrediction vectors
sale_price <- df$SalePrice
predicted_sale_price <- dt$SalePricePrediction

# Perform the Kolmogorov-Smirnov test
ks_result <- ks.test(sale_price, predicted_sale_price)

# Print the test result
print(ks_result)