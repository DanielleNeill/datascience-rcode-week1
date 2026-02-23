# Week 4 – Task 1 Correlation between variables
# 
# ---------------------------------------------------------

# Download & Import the Iris Dataset 
# 1) Download the CSV from Kaggle
# 2) Place in  project folder (or setwd to the folder)
# 3) adjust filename
# iris <- read.csv("Iris.csv")
# head(iris)
# str(iris)
# Kaggle version sometimes has columns like: Id, SepalLengthCm, SepalWidthCm, PetalLengthCm, PetalWidthCm, Species
# If so, create a matching numeric dataframe:
# iris_num <- iris[, c("SepalLengthCm", "SepalWidthCm", "PetalLengthCm", "PetalWidthCm")]
# names(iris_num) <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")

# Use built-in iris data set
data(iris)

# Data check
str(iris)
head(iris)

# 1) Correlation test (Pearson) 
cor.test(iris$Sepal.Length, iris$Sepal.Width, method="pearson") # takes 2 numeric vectors, computes Pearson correlation & tests significance 

#ct <- cor.test(iris_num$Sepal.Length, iris_num$Sepal.Width, method = "pearson")
#ct  # prints full output

# Extract key values if you want to print them nicely:
#cat("\nPearson r:", round(ct$estimate, 4),
 #   "\nP-value:", round(ct$p.value, 4),
 #   "\n95% CI:", round(ct$conf.int[1], 4), "to", round(ct$conf.int[2], 4), "\n")

# Create a scatter plot
plot(iris$Sepal.Length, iris$Sepal.Width,
     main = "Scatterplot of Sepal Length vs Sepal Width",
     xlab = "Sepal Length",
     ylab = "Sepal Width")

abline(lm(Sepal.Width ~ Sepal.Length, data = iris), col = "red", lwd = 2)
# Create an adjacency matrix
cor(iris[c("Sepal.Length","Sepal.Width","Petal.Length","Petal.Width")])

# Create SPLOM graphics
#pairs(iris[c("Sepal.Length","Sepal.Width", "Petal.Length","Petal.Width")])

#install.packages("psych")
#library(psych)
#pairs.panels(iris[c("Sepal.Length","Sepal.Width","Petal.Length","Petal.Width")])