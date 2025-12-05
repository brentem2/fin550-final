
# runtime: approximately 40 minutes

# importing packages and reading data
library(tidyverse)
library(haven)
library(broom)
library(dplyr)
# install.packages("gbm")
library(gbm)
historic_original <- read.csv("historic_property_data.csv")
predict_original <- read.csv("predict_property_data.csv")
codebook <- read.csv("codebook.csv")
dim(historic_original)
dim(predict_original)

# copying data
predict <- predict_original
historic <- historic_original

# removing predictors marked as FALSE in codebook
drop_vars <- codebook$var_name_standard[codebook$var_is_predictor == FALSE]
drop_vars <- unique(drop_vars[!is.na(drop_vars)])

historic <- historic[, !(names(historic) %in% drop_vars)]
predict <- predict[, !(names(predict) %in% drop_vars)]

dim(historic)
dim(predict)

# converting logical indicators to numeric and fill NA
logic_vars <- c("ind_garage", "ind_arms_length")

# convert TRUE/FALSE to 1/0
for (v in logic_vars) {
  historic[[v]] <- as.numeric(historic[[v]])
  predict[[v]]  <- as.numeric(predict[[v]])
  
  # fill NA with median from historic
  med_val <- median(historic[[v]], na.rm = TRUE)
  
  historic[[v]][is.na(historic[[v]])] <- med_val
  predict[[v]][is.na(predict[[v]])]  <- med_val
}

# check NA again
colSums(is.na(historic))[logic_vars]
colSums(is.na(predict))[logic_vars]


# filling numeric NA with median from historic data

num_vars <- sapply(historic, is.numeric)

for (v in names(historic)[num_vars]) {
  # computing median from historic only
  med_val <- median(historic[[v]], na.rm = TRUE)
  
  # filling NA in historic data
  historic[[v]][is.na(historic[[v]])] <- med_val
  
  # if variable exists in predict, fill NA in predict
  if (v %in% names(predict)) {
    predict[[v]][is.na(predict[[v]])] <- med_val
  }
}


# filling categorical NA as a new level "NA"

# treat both factor and character as categorical
cat_vars <- sapply(historic, function(x) is.factor(x) || is.character(x))

for (v in names(historic)[cat_vars]) {
  # convert to factor first
  historic[[v]] <- as.factor(historic[[v]])
  if (v %in% names(predict)) {
    predict[[v]] <- as.factor(predict[[v]])
  }
  
  # add a new level for missing values
  historic[[v]] <- addNA(historic[[v]])
  levels(historic[[v]])[is.na(levels(historic[[v]]))] <- "NA"
  
  if (v %in% names(predict)) {
    predict[[v]] <- addNA(predict[[v]])
    levels(predict[[v]])[is.na(levels(predict[[v]]))] <- "NA"
  }
}

# reducing cardinality

### Step 1: categorical columns in historic data
cat_vars <- names(historic)[sapply(historic, is.factor)]

### Step 2: Top10 + Other
for (v in cat_vars) {
  
  # A. top 10 levels in each columns from historic data
  top_vals <- names(sort(table(historic[[v]]), decreasing = TRUE))[1:10]
  
  # B. historic collapse
  historic[[v]] <- ifelse(
    historic[[v]] %in% top_vals,
    as.character(historic[[v]]),
    "Other"
  )
  historic[[v]] <- factor(historic[[v]])
  
  # C. predict collapse (using top 10 from historic)
  if (v %in% names(predict)) {
    predict[[v]] <- ifelse(
      predict[[v]] %in% top_vals,
      as.character(predict[[v]]),
      "Other"
    )
    predict[[v]] <- factor(predict[[v]])
  }
}

# making the price more stable using log function
historic$sale_price <- log(historic$sale_price)

# remaining columns
names(historic)

# set seed for cross validation
set.seed(24)

# our model
boost_cv_final <- gbm(
  formula = sale_price ~ .,
  data = historic,
  distribution = "gaussian",   # regression
  n.trees = 5000,              # large number, CV will choose best
  interaction.depth = 3,       # tree depth
  shrinkage = 0.01,            # learning rate
  bag.fraction = 0.8,          # subsampling
  cv.folds = 5,                # 5-fold CV
  verbose = FALSE
)

# finding best number of trees (based on CV)
best_iter_final <- gbm.perf(boost_cv_final, method = "cv")
best_iter_final

# variable importance plot
summary(boost_cv_final, 
        n.trees = best_iter_final,
        las = 2,
        cBars = 15,
        main = "Top Predictors of Property Value",
        cex.names = 0.8)

# CV error for each tree
cv_error_final <- boost_cv_final$cv.error   

# MSE of the best tree
mse_best_final <- cv_error_final[best_iter_final]
mse_best_final

### generating predictions for prediction data
# 1. use final boosting model to predict log(sale_price)
pred_log <- predict(
  boost_cv_final,
  newdata = predict,
  n.trees = best_iter_final
)

# 2. convert the log predictions back to the original sale_price scale
assessed_val <- exp(pred_log)

# 3. create the output dataframe with the columns pid and assessed_value
assessed_value <- data.frame(
  pid = predict$pid,
  assessed_value = round(assessed_val, 2)
)

# 4. export csv
write.csv(
  assessed_value,
  file = "assessed_value.csv",
  row.names = FALSE
)

# create df of assessed_value
assessed_value <- data.frame(
  pid = predict$pid,
  assessed_value = round(assessed_val, 2)
)

# Get summary statistics for predicted values
cat("\n=== Summary Statistics of Assessed Property Values ===\n\n")
summary(assessed_value$assessed_value)
cat("\nStandard Deviation:", format(sd(assessed_value$assessed_value), big.mark=","), "\n")
