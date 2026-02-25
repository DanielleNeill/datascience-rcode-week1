# Week 4 Task 3 - Logistic Regression
# Logistic regression models are used to predict the
# probability of a binary outcome.
# Using the rundata.csv
# ---------------------------------------------------------

# -- Build a Logistic Regression Model --

# 1) Create the binary outcome
rundata$superrun = ifelse(rundata$FinalRun >= 45, 1, 0) # converts continuous outcome to binary
head(rundata) # sanity check it exists

# 2) Fit the logistic model
logitModel <- glm(superrun ~ FirstRun + SecondRun, 
                  data = rundata, 
                  family = binomial(link = "logit"))
# 3) Print summary
summary(logitModel)

# 4) Compute the odds rations 
exp(coef(logitModel))

# 5) Compute the confidence intervals
exp(cbind(OR = coef(logitModel), 
          confint(logitModel)))

