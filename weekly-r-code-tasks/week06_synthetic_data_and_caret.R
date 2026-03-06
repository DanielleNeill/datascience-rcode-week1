# -------------------------------------------
# Week 6 - Synthetic Data in Machine Learning
# - Exploring the Caret package
# -------------------------------------------

# Activate the caret package
library(caret)

# Import the Kaggle Breast Cancer Wisconsin data set
bc_data <- read.csv("weekly-r-code-tasks/datasets/breast_cancer_wisconsin.csv")

# Select all rows and the first 32 columns
bc_data <- bc_data[,c(1:32)]

# Sanity check columns after subsetting
str(bc_data)

# Convert the data$diagnosis variable (label) to a factor()
bc_data$diagnosis <- as.factor(bc_data$diagnosis)

# Sanity check 
levels(bc_data$diagnosis)
table(bc_data$diagnosis)

# Create train/test split (70/30) using createDataPartition function 
partition <- createDataPartition(bc_data$diagnosis, p = 0.7, list = FALSE) 
# this function creates indices for stratified split (keeps class proportions similar across sets)
# - the argument p = the proportion for the training set
trainingData <- bc_data[partition,] # trainingData gets 70%
testData <- bc_data[-partition,] # testData gets remaining 30%
set.seed(123) # ensure results are reproducible

# Train a KNN model with caret 
model <- train(diagnosis~., method = "knn", data = trainingData) 
# diagnosis~ - use this column as the label and predict it using all other columns as features
# caret automatically tunes some k values and reports performance

# Review the model output
model

# Predict on the test set (test the model)
testingTheModel <- predict(model, newdata = testData) # returns predicted class labels (factor)

# Confusion matrix and evaluation metrics
confusionMatrix(testingTheModel, testData$diagnosis)

# Display the No Information Rate (NIR) 
table(testData$diagnosis) # NIR - proportion of the data with the majority class

# Test if accuracy beats the NIR (prop.test)
# statistical test to get p-value comparing proportion of correctly
# classified cases (accuracy) vs. the no-information rate
prop.test(c(116,107),c(170,170)) # compares 2 proportions (116/170 = model correct), (107/170 = majority class baseline correct)
# If p-value is not small, the model isn’t significantly better than baseline

# Add 10-fold cross-validation
control <- trainControl(method = "repeatedcv", number = 10, savePredictions = TRUE)
model <- train(diagnosis~., method = "knn", data = trainingData, trControl = control)
model

# Inspect the CV predictions for each fold 
cv<-model$pred
cv
table(model$pred$Resample)

# Display the range of machine learning algorithms available in caret
names(getModelInfo()) # prints model IDs

# -- Try a different technique --
# Train a Support Vector Machines (SVM) 
model <- train(diagnosis~., method = "svmLinear", 
               data = trainingData, trControl = control)
model

cv<-model$pred
table(model$pred$Resample)

# -------------------
# Synthetic Data
# -------------------

#Install/load SMOTE package
#install.packages("smotefamily")
library(smotefamily)

# Generate an imbalanced dataset (1000 samples, 70% majority class)
dataSet = sample_generator(1000, ratio = 0.70)
table(dataSet$result)

# Apply SMOTE to produce a new dataset with improved class balance 
# - Synthesises new minority-class points based on nearest neighbours
generateData = SMOTE(dataSet[,c(1,2)], dataSet[,c(3)], K=5)
newDataSet <- generateData$data
table(newDataSet$class)
