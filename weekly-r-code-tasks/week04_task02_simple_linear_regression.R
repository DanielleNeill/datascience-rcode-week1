# Week 4 Task 2 - Simple Linear Regression
# Simple linear regression models one predictor and one outcome.
# Using the rundata.csv
# ---------------------------------------------------------

# Create a scatter plot
plot(rundata$FirstRun, rundata$SecondRun)

# Predict SecondRun using FirstRun
plot(rundata$FirstRun, rundata$SecondRun)
# Fit a linear regression model
reg1 <- lm(rundata$SecondRun ~ rundata$FirstRun) 
# Extract intercept and slope
abline(reg1) 
summary(reg1)

# Compute the Pearson Correlation Coefficient between FirstRun and SecondRun
cor(rundata$FirstRun, rundata$SecondRun)

# Check if the Correlation is significant
cor.test(rundata$FirstRun, rundata$SecondRun)

# Create a Multiple Regression Model to predict the distance achieved in the final run based on the previous runs
lma <- lm(rundata$FinalRun ~ FirstRun + SecondRun, data = rundata)
summary(lma)

# Predict the final run distance based on a new runner who has only ran the first 2 runs
# Fit linear model
lma <- lm(FinalRun ~ FirstRun + SecondRun, data = rundata)

# Create new data
newdata <- data.frame(FirstRun=22, SecondRun=25)
predict(lma, newdata)

# Model validation
# Randomly shuffle data so the split is random and reproducible
set.seed(12345)
run2 <- rundata[ order( runif(99) ) , ]

# # Split into training and testing sets to prevent overfitting (First 80 → training data, Last 19 → testing data)
lma <- lm(FinalRun ~ FirstRun + SecondRun, data = run2[c(1:80),])
testing <- run2[c(81:99), ]

# Make Predictions on Test Data (model evaluation)
predictions <- predict(lma, testing)

# Calculate Prediction Errors
diff <- predictions - testing$FinalRun

# Difference between predicted and actual (absolute errors (ignore direction))
diff_ABS <- abs(diff)

# Average Prediction Error
mean(diff)

# Visualising Errors
hist(diff_ABS)
boxplot(diff_ABS)

# How many predicted distances of the final run were higher than the real distance of the final run?
length( diff[diff> 0] )

# How many predicted distances were within 2km of the real distance of the final run?
length( diff_ABS[diff_ABS<=2] )

testing$prediction <- predictions
testing$difference <- diff_ABS
