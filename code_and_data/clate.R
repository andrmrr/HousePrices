
path = dirname(rstudioapi::getSourceEditorContext()$path)
setwd(path)

df <- read.csv("train_cleaned.csv")
df_test <- read.csv("test_cleaned.csv")

# If you can improve linear relations or limit the effect of influential data, 
# ... you must consider suitable transformations for variables. 

# I start by finding correlation coefficients of the numeric variables on the target variable and plotting
# the relationships to see if any non-linear trends stand out. 


cor(df$MSSubClass, df$SalePrice)
#-.084
plot(df$MSSubClass, df$SalePrice)
# no obvious trend

cor(df$LotFrontage, df$SalePrice)
#.33
plot(df$LotFrontage, df$SalePrice)
# Apparent moderate linear relationship - high variability

cor(df$LotArea, df$SalePrice)
#.26
plot(df$LotArea, df$SalePrice, xlim = c(0,50000))
# Positive linear relationship with high variability

cor(df$OverallQual, df$SalePrice)
#.791
plot(df$OverallQual, df$SalePrice)
# Strong positive relationship that appears slightly non-linear - moderate variability
# Honestly I think a linear function would fit pretty well

cor(df$OverallCond, df$SalePrice)
#-.078   interesting that this does not have a strong correlation
# Perhaps this could be used to explain the variablity within year built
plot(df$OverallCond, df$SalePrice)

cor(df$YearBuilt, df$SalePrice)
#.523
plot(df$YearBuilt, df$SalePrice)
# non-linear relationship 

cor(df$YearRemodAdd, df$SalePrice)
#.507 
plot(df$YearRemodAdd, df$SalePrice)
# Seems linear

# Just because they have similar correlations w/SalesPrice, let's figure out if YearRemodAdd and YearBuilt experience collinearity
cor(df$YearBuilt, df$YearRemodAdd)
#.593   Suggests that there is not (strong) colinearity

cor(df$MasVnrArea, df$SalePrice)
# .473
plot(df$MasVnrArea, df$SalePrice)
# No apparent non-linear trend. If we eliminate the x=0 values, we should get a sronger cor()

cor(df$BsmtFinSF1, df$SalePrice)
# .386
plot(df$BsmtFinSF1, df$SalePrice)
# I'm going to go with linear; hard to say

cor(df$BsmtFinSF2, df$SalePrice)
# -.011
plot(df$BsmtFinSF2, df$SalePrice)
# No apparent relationship

cor(df$BsmtUnfSF, df$SalePrice)
# .214
plot(df$BsmtUnfSF, df$SalePrice)
# No non-linear relationships present

cor(df$TotalBsmtSF, df$SalePrice)
# .614
plot(df$TotalBsmtSF, df$SalesPrice)
#  A relatively high correlation was calculated but the plot doesn't seem to indicate high
#  ...correlation. Nevertheless no non-linear relationship stands out.

cor(df$X1stFlrSF, df$SalePrice)
# .606
plot(df$X1stFlrSF, df$SalePrice)
# Relationship appears fairly linear, looks like maybe a hint degree of non-linear.

cor(df$X2ndFlrSF, df$SalePrice)
# .319
plot(df$X2ndFlrSF, df$SalePrice)
# This would have a much much stronger correlation if we eliminated samples w/ a value of 0
# I think a line would match pretty well, but the relationship appears slightly non-linear

cor(df$LowQualFinSF, df$SalePrice)
# .026
plot(df$LowQualFinSF, df$SalePrice)
# Almost all of the data falls on x = 0 zero. No apparent trend.

cor(df$GrLivArea, df$SalePrice)
#.709
plot(df$GrLivArea, df$SalePrice)
# Linear

cor(df$BsmtFullBath, df$SalePrice)
# .227
plot(df$BsmtFullBath, df$SalePrice)
# With only 4 x-axis number, it is hard to visualize any trend

cor(df$BsmtHalfBath, df$SalePrice)
# -.017
plot(df$BsmtHalfBath, df$SalePrice)
# Hard to visualize any trend; most data concentrated at x = 0

cor(df$FullBath, df$SalePrice)
# .561
plot(df$FullBath, df$SalePrice)
# Only 4 x-axis numbers present, but a positive trend is visible. I cannot distinguish
# ...any non linear trends.

## IDEA: Maybe make a variable that takes into account the number of full and half bathrooms
# I think that the # of half bathrooms will explain the variance within the full bathrooms:
# Make 12 catergories: 0 full bathroom 0 all the way to 3 full bathrooms and 2 half bathrooms.

cor(df$HalfBath, df$SalePrice)
# .284
plot(df$HalfBath, df$SalePrice)
# slight positive trend

cor(df$BedroomAbvGr, df$SalePrice)
# .168
plot(df$BedroomAbvGr, df$SalePrice)
# No apparent non-linear trend

cor(df$KitchenAbvGr, df$SalePrice)
# -.136
plot(df$KitchenAbvGr, df$SalePrice)
# No visible trend

cor(df$TotRmsAbvGrd, df$SalePrice)
# .533
plot(df$TotRmsAbvGrd, df$SalePrice)
# clear linear relationship

cor(df$Fireplaces, df$SalePrice)
# .467
plot(df$Fireplaces, df$SalePrice)
# No visible evidence of a non-linear relationship

cor(df$GarageYrBlt, df$SalePrice)
# Messed up by houses with no garage!
plot(df$GarageYrBlt, df$SalePrice, xlim = c(1900,2010))
# non-linear!

cor(df$GarageCars, df$SalePrice)
# . 640
plot(df$GarageCars, df$SalePrice)
# Slightly non-linear relation

cor(df$GarageArea, df$SalePrice)
# .623
plot(df$GarageArea, df$SalePrice)
# non-linear!

cor(df$WoodDeckSF, df$SalePrice)
# .324
plot(df$WoodDeckSF, df$SalePrice)
# No visible non-linear relationship

cor(df$OpenPorchSF, df$SalePrice)
# .316
plot(df$OpenPorchSF, df$SalePrice)
# Hard to see much of a relationship

cor(df$EnclosedPorch, df$SalePrice)
# -.129
plot(df$EnclosedPorch, df$SalePrice)
# Doesn't seem to explain much, but correlation would be stronger if eliminate X=0

cor(df$X3SsnPorch, df$SalePrice)
# .0446
plot(df$X3SsnPorch, df$SalePrice)
# Almost all values are zero: useless

cor(df$ScreenPorch, df$SalePrice)
# .111
plot(df$ScreenPorch, df$SalePrice)
# No non linear relation, cor would be stronger if throw out x = 0

cor(df$PoolArea, df$SalePrice)
# .092
plot(df$PoolArea, df$SalePrice)
# Very few houses have pools: don't use

cor(df$MiscVal, df$SalePrice)
# -.021
plot(df$MiscVal, df$SalePrice)
# Very few non-zero X values: don't use

cor(df$MoSold, df$SalePrice)
# .046
plot(df$MoSold, df$SalePrice)
# No apparent relation

cor(df$YrSold, df$SalePrice)
# -.029
plot(df$YrSold, df$SalePrice)
# No apparent relation



# Now I will perform transformations on the variables that share non-linear relationships
# ... with Sale Price.


# First non-linear transformation:

# Transform year built to make the first year in the data set 0:
min_year <- min(df$YearBuilt)
df$transformed_year <- df$YearBuilt - min_year

#plot(df$YearBuilt, df$SalePrice)
#model_YearBuilt<- lm(SalePrice ~ poly(transformed_year,2, raw = FALSE, coefs = NULL), data=df)
#plot(df$transformed_year, df$SalePrice, xlim = c(0, 140))
#lines(sort(df$transformed_year), fitted(m)[order(df$transformed_year)], col="red", type="l")

# Use the coefficients from the non-linear regression to transform the data
df$transformed_year2 <- df$transformed_year^2 * 831027.5 + df$transformed_year * 1586708
# I found that squaring that result improves the linearity
df$transformed_year3 <- df$transformed_year2^2
plot(df$transformed_year3, df$SalePrice)
cor(df$transformed_year3, df$SalePrice)
# .588
lm_model <- lm(df$SalePrice ~ df$transformed_year3)
# Add the line of best fit to the plot
abline(lm_model, col = "red")

df$transformed_year4 <- df$transformed_year^2
cor(df$transformed_year4, df$SalePrice)
#. 566


# 2nd transformation: GarageYrBuilt

# Must deal with influential data: GarageYrBuilt = 0 (no garage)
# try:

plot(df$GarageYrBlt,df$SalePrice)

# by transforming the data in this way, it successfully deals with the GarageYrBuilt = 0 (no garage) data
df$GarageYrBlt_transformed <- ifelse(df$GarageYrBlt != 0, df$GarageYrBlt - min(df$GarageYrBlt[df$GarageYrBlt != 0]), 0)
plot(df$GarageYrBlt_transformed,df$SalePrice)

# Now we must make this relationship linear:

# We start by find the corresponding non-linear model
model_GarageYrBlt<- lm(SalePrice ~ poly(GarageYrBlt_transformed,2, raw = FALSE, coefs = NULL), data=df)
plot(df$GarageYrBlt_transformed, df$SalePrice)
lines(sort(df$GarageYrBlt_transformed), fitted(model_GarageYrBlt)[order(df$GarageYrBlt_transformed)], col="red", type="l")

# Now we use this to transform the variable:

df$GarageYrBlt_transformed2 <- 1572718 * df$GarageYrBlt_transformed + 639247.2 * df$GarageYrBlt_transformed^2

plot(df$GarageYrBlt_transformed2, df$SalePrice)
# Add the line of best fit to the plot
lm_model_GarageYrBlt2 <- lm(df$SalePrice ~ df$GarageYrBlt_transformed2)
abline(lm_model_GarageYrBlt2, col = "red")
cor(df$GarageYrBlt, df$SalePrice)
# .261
cor(df$GarageYrBlt_transformed2, df$SalePrice)
# .555
df$GarageYrBlt_transformed3 <- df$GarageYrBlt_transformed^2
cor(df$GarageYrBlt_transformed3, df$SalePrice)
# .556



# Now lets transform GarageArea

df$GarageArea_transformed <- ifelse(df$GarageArea != 0, df$GarageArea - min(df$GarageArea[df$GarageArea != 0]), 0)


plot(df$GarageArea_transformed,df$SalePrice)

# We start by find the corresponding non-linear model
model_GarageArea<- lm(SalePrice ~ poly(GarageArea_transformed,2, raw = FALSE, coefs = NULL), data=df)
lines(sort(df$GarageArea_transformed), fitted(model_GarageArea)[order(df$GarageArea_transformed)], col="red", type="l")
lm_model_GarageArea <- lm(df$SalePrice ~ df$GarageArea_transformed)
abline(lm_model_GarageArea, col = "red")
# Shows relationship is actually linear.



# Let's move on to OverallQual

plot(df$OverallQual, df$SalePrice)
cor(df$OverallQual, df$SalePrice)
lm_model_OverallQual <- lm(df$SalePrice ~ df$OverallQual)
abline(lm_model_OverallQual, col = "red")

# We try the same method
model_OverallQual <- lm(SalePrice ~ poly(OverallQual,2, raw = FALSE, coefs = NULL), data=df)
lines(sort(df$OverallQual), fitted(model_OverallQual)[order(df$OverallQual)], col="red", type="l")
# Use the quadratic model coefficients to transform the data
df$OverallQual2 <- 2400197 * df$OverallQual + 697256.8 * df$OverallQual^2

plot(df$OverallQual2, df$SalePrice)
cor(df$OverallQual2, df$SalePrice)
#.813
lm_model_OverallQual2 <- lm(df$SalePrice ~ df$OverallQual2)
abline(lm_model_OverallQual2, col = "red")
# Not perfect, but significantly better

df$OverallQual3 <- df$OverallQual^2
df_test$OverallQual3 <- df_test$OverallQual^2
plot(df$OverallQual3, df$SalePrice)
cor(df$OverallQual3, df$SalePrice)
# This is slightly better


# Now we transfrom X1ndFlrSF

plot(df$X1stFlrSF, df$SalePrice)
cor(df$X1stFlrSF, df$SalePrice)

model_X1 <- lm(SalePrice ~ poly(X1stFlrSF,2, raw = FALSE, coefs = NULL), data=df)
lines(sort(df$X1stFlrSF), fitted(model_X1)[order(df$X1stFlrSF)], col="red", type="l")

# I beleive an outlier is throwing off the resulting non-linear regression
# It's only 1 data point, I set it to the middle and the regression becomes great
df$X1stFlrSF_removeOutlier <- ifelse(df$X1stFlrSF > 3500, 1000, df$X1stFlrSF)
plot(df$X1stFlrSF_removeOutlier, df$SalePrice)
cor(df$X1stFlrSF_removeOutlier, df$SalePrice)
#.626
model_X1_2 <- lm(SalePrice ~ poly(X1stFlrSF_removeOutlier,2, raw = FALSE, coefs = NULL), data=df)
lines(sort(df$X1stFlrSF_removeOutlier), fitted(model_X1_2)[order(df$X1stFlrSF_removeOutlier)], col="red", type="l")

# Let's make it linear now:

df$X1stFlrSF_transformed <- 1898614 * df$X1stFlrSF_removeOutlier + 170652.5 * df$X1stFlrSF_removeOutlier^2
plot(df$X1stFlrSF_transformed, df$SalePrice)
cor(df$X1stFlrSF_transformed, df$SalePrice)
#.623 This is actually worse! So perhaps the relationship was linear?
lm_model_X1stFlrSF <- lm(df$SalePrice ~ df$X1stFlrSF_transformed)
abline(lm_model_X1stFlrSF, col = "red")

# Nevertheless, dealing with the sever outlier improved the correlation coefficient by about 2%



# Next up: X2ndFlrSF

plot(df$X2ndFlrSF, df$SalePrice)

# We need to eliminate influential data:  X2ndFlrSF = 0

subset_df_X2ndFlrSF <- df[df$X2ndFlrSF > 0, c("X2ndFlrSF", "SalePrice")]

# Create a scatter plot
plot(subset_df_X2ndFlrSF$X2ndFlrSF, subset_df_X2ndFlrSF$SalePrice, 
     main = "Plot of X2ndFlrSF vs SalePrice",
     xlab = "X2ndFlrSF", ylab = "SalePrice")
cor(subset_df_X2ndFlrSF$X2ndFlrSF, subset_df_X2ndFlrSF$SalePrice)
# .673

model_X2 <- lm(SalePrice ~ poly(X2ndFlrSF,2, raw = FALSE, coefs = NULL), data=subset_df_X2ndFlrSF)
lines(sort(subset_df_X2ndFlrSF$X2ndFlrSF), fitted(model_X2)[order(subset_df_X2ndFlrSF$X2ndFlrSF)], col="red", type="l")

# We use this model to transform the data
subset_df_X2ndFlrSF$X2ndFlrSF_tranformed <- 1429718 * subset_df_X2ndFlrSF$X2ndFlrSF + 367659.3 * subset_df_X2ndFlrSF$X2ndFlrSF^2
plot(subset_df_X2ndFlrSF$X2ndFlrSF_tranformed, subset_df_X2ndFlrSF$SalePrice)
cor(subset_df_X2ndFlrSF$X2ndFlrSF_tranformed, subset_df_X2ndFlrSF$SalePrice)
# .695
lm_model_subset_X2 <- lm(subset_df_X2ndFlrSF$SalePrice ~ subset_df_X2ndFlrSF$X2ndFlrSF_tranformed)
abline(lm_model_subset_X2, col = "red")

# Don't forget that this model can only be used for predicting where X2ndFlrSF > 0
# Clarification: the reason we eliminated 



# Now to GarageCars:

plot(df$GarageCars, df$SalePrice)

model_GarageCars <- lm(SalePrice ~ poly(GarageCars,2, raw = FALSE, coefs = NULL), data=df)
lines(sort(df$GarageCars), fitted(model_GarageCars)[order(df$GarageCars)], col="red", type="l")

df$GarageCars_transformed <- df$GarageCars^2
plot(df$GarageCars_transformed, df$SalePrice)
cor(df$GarageCars_transformed, df$SalePrice)


lm_model_GarageCars <- lm(df$SalePrice ~ df$GarageCars)
abline(lm_model_GarageCars, col = "red")






#########################################################
#########################################################
#########################################################

# Apart from the retained factor variables, you can consider other categorical variables that
# can be defined from categorized numeric variables. Do not forget to implement new
# variable definitions in the test sample.


# Lets try to create a numeric categorical variable of Full and Half Bathroom combos:
# Create a new column with combined information
df$Bathrooms_factor <- interaction(df$FullBath, df$HalfBath, drop = TRUE)

# Convert the combined baths to numeric factors
df$CombinedBathsNumeric <- as.numeric(df$Bathrooms_factor)

plot(df$CombinedBathsNumeric, df$SalePrice)
cor(df$CombinedBathsNumeric, df$SalePrice)
# This method is worse


df$Bathrooms <- 3 * df$FullBath + df$HalfBath
df$TotalBathrooms <- 3 * df$FullBath + df$HalfBath + 3 * df$BsmtFullBath + df$BsmtHalfBath

plot(df$TotalBathrooms, df$SalePrice)
lm_model_bathrooms <- lm(df$SalePrice ~ df$TotalBathrooms)
abline(lm_model_bathrooms, col = "red")
cor(df$Bathrooms, df$SalePrice)
cor(df$TotalBathrooms, df$SalePrice)

# df$Bathrooms is the best

# You must take into account possible interactions between categorical and numerical variables

# First let's take a look at the categories and sales price:
# The problem with these graphs is the most prevalent categories dominate, but you can still get a decent picture.
# However, if a varaible is not common enought to appear, this could suggest it is not prevelent enough to use in a model.

library(ggplot2)



# MSZoning
ggplot(df, aes(x = SalePrice, y = 1, color = MSZoning)) +
  geom_point(size = 5) +
  labs(x = "Sale Price", y = NULL) +
  theme_minimal() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
# Not useful

# Street
ggplot(df, aes(x = SalePrice, y = 1, color = Street)) +
  geom_point(size = 5) +
  labs(x = "Sale Price", y = NULL) +
  theme_minimal() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
# Not useful


# Utilities
ggplot(df, aes(x = SalePrice, y = 1, color = Utilities)) +
  geom_point(size = 5) +
  labs(x = "Sale Price", y = NULL) +
  theme_minimal() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
# Not useful

# Neighborhood
ggplot(df, aes(x = SalePrice, y = 1, color = Neighborhood)) +
  geom_point(size = 5) +
  labs(x = "Sale Price", y = NULL) +
  theme_minimal() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
# Not useful; too many factors

# MasVnrType
ggplot(df, aes(x = SalePrice, y = 1, color = MasVnrType)) +
  geom_point(size = 5) +
  labs(x = "Sale Price", y = NULL) +
  theme_minimal() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
# Useful

# Foundation
ggplot(df, aes(x = SalePrice, y = 1, color = Foundation)) +
  geom_point(size = 5) +
  labs(x = "Sale Price", y = NULL) +
  theme_minimal() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
# Useful


# BsmtExposure
ggplot(df, aes(x = SalePrice, y = 1, color = BsmtExposure)) +
  geom_point(size = 5) +
  labs(x = "Sale Price", y = NULL) +
  theme_minimal() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
# Slightly useful

# GarageType
ggplot(df, aes(x = SalePrice, y = 1, color = GarageType)) +
  geom_point(size = 5) +
  labs(x = "Sale Price", y = NULL) +
  theme_minimal() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
# Useful


# Heating
ggplot(df, aes(x = SalePrice, y = 1, color = Heating)) +
  geom_point(size = 5) +
  labs(x = "Sale Price", y = NULL) +
  theme_minimal() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
# Probably not useful

# Sale Condition
ggplot(df, aes(x = SalePrice, y = 1, color = SaleCondition)) +
  geom_point(size = 5) +
  labs(x = "Sale Price", y = NULL) +
  theme_minimal() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
# Maybe useful


########################
# Now let's try finding interactions between numeric and categorical variables using 2d color coded plots






######################
######################
######################

# The resulting model should be interpreted in terms of the relationships of selected
# predictors and its effect on the response variable.

# You have to apply your final model to the test sample and roughly assess forecasting capability


#andreja



# Remove outliers
remove_outliers<- function(data, column1_name, column2_name) {
  column1_data <- data[[column1_name]]
  
  q1 <- quantile(column1_data, 0.25)
  q3 <- quantile(column1_data, 0.75)
  iqr <- q3 - q1
  
  lower_bound <- q1 - 3 * iqr
  upper_bound <- q3 + 3 * iqr
  
  filtered_data <- data[!(column1_data < lower_bound | column1_data > upper_bound), ]
  
  column2_data <- filtered_data[[column2_name]]
  
  q1 <- quantile(column2_data, 0.25)
  q3 <- quantile(column2_data, 0.75)
  iqr <- q3 - q1
  
  lower_bound <- q1 - 3 * iqr
  upper_bound <- q3 + 3 * iqr
  
  filtered_data <- filtered_data[!(column2_data < lower_bound | column2_data > upper_bound), ]
  
  return(filtered_data[c(column1_name, column2_name)])
}

la_lf <- remove_outliers(df, "LotArea", "LotFrontage")

cor(la_lf[,1], la_lf[,2])
plot(la_lf[,1], la_lf[,2])
#0.54
#Moderately correlated

oq_oc <- remove_outliers(df, "OverallQual", "OverallCond")
cor(oq_oc[,1], oq_oc[,2])
plot(oq_oc[,1], oq_oc[,2])
cor(df$OverallQual, df$OverallCond)
#-0.09
#Uncorrelated

yb_yr <- remove_outliers(df, "YearBuilt", "YearRemodAdd")
plot(yb_yr[,1], yb_yr[,2])
cor(yb_yr[,1], yb_yr[,2])
#0.59
#Moderately correlated

yb_yg <- remove_outliers(df, "YearBuilt", "GarageYrBlt")
plot(yb_yg[,1], yb_yg[,2])
cor(yb_yg[,1], yb_yg[,2])
#0.82
#Highly correlated


#Porches 
df$TotalPorchSF <- df$WoodDeckSF + df$OpenPorchSF + df$EnclosedPorch + df$X3SsnPorch + df$ScreenPorch
plot(df$TotalPorchSF, df$SalePrice)
cor(df$TotalPorchSF, df$SalePrice)
#0.39
#Not really correlated

#TotalLivingArea
df$TotalLivingArea <- df$GrLivArea + df$BsmtFinSF1 + df$BsmtFinSF2
df_test$TotalLivingArea <- df_test$GrLivArea + df_test$BsmtFinSF1 + df_test$BsmtFinSF2
tla_sp <- remove_outliers(df, "TotalLivingArea", "SalePrice")
plot(tla_sp[,1], tla_sp[,2])
cor(tla_sp[,1], tla_sp[,2])
#0.73 Correlated
cor(df$GrLivArea, df$SalePrice)
plot(df$TotalLivingArea, df$SalePrice)


ggplot(df, aes(x = SalePrice, y = MSZoning, color = MSZoning)) +
  geom_point(size = 5) +
  geom_violin(position = "stack")
  labs(x = "Sale Price", y = NULL) +
  theme_minimal() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
  
model <- lm(df$SalePrice ~ df$OverallQual3 * df$TotalLivingArea * df$YearBuilt * df$Neighborhood)
summary(model)

predictions <- predict(model, newdata = df_test)
predictions
rsquared <- 1 - (sum((df_test$SalePrice - predictions)^2) / sum((df_test$SalePrice - mean(df_test$SalePrice))^2))
rsquared


#Validation tests
par(mfrow=c(1,1))
acf(df$SalePrice)
shapiro.test(df$SalePrice) # Conclusion: Not normally distributed
 
