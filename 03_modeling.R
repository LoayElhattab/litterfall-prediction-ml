# 1. Loading Libraries
library(rpart)
library(rpart.plot)
library(e1071)
library(randomForest)

# 2. Utility & Split Configuration
calculate_metrics <- function(actual, predicted) {
  rss <- sum((predicted - actual) ^ 2)
  tss <- sum((actual - mean(actual)) ^ 2)
  r_squared <- 1 - rss/tss
  mae <- mean(abs(actual - predicted))
  rmse <- sqrt(mean((actual - predicted) ^ 2))
  return(list(R_squared = r_squared, MAE = mae, RMSE = rmse))
}

# 80/20 Train-Test Split
set.seed(42)
split_index <- sample(seq_len(nrow(final_dataset_onehot)), size = 0.8 * nrow(final_dataset_onehot))
train_data_onehot <- final_dataset_onehot[split_index, ]
test_data_onehot <- final_dataset_onehot[-split_index, ]

# ---------------------------------------------------------
# MODEL 1: Linear Regression
# ---------------------------------------------------------
# The report noted they dropped back to the full dataset predictors after testing selective features.
lr_model <- lm(`Total(Mg per ha per yr)` ~ ., data = train_data_onehot)
summary(lr_model)

lr_train_predictions <- predict(lr_model, newdata = train_data_onehot)
lr_test_predictions <- predict(lr_model, newdata = test_data_onehot)

lr_train_metrics <- calculate_metrics(train_data_onehot$`Total(Mg per ha per yr)`, lr_train_predictions)
lr_test_metrics <- calculate_metrics(test_data_onehot$`Total(Mg per ha per yr)`, lr_test_predictions)

# ---------------------------------------------------------
# MODEL 2: Regression Tree
# ---------------------------------------------------------
rt_model <- rpart(
  `Total(Mg per ha per yr)` ~ .,
  data = train_data_onehot,
  method = "anova",
  control = rpart.control(minsplit = 20, cp = 0.01)
)

rt_train_predictions <- predict(rt_model, newdata = train_data_onehot)
rt_test_predictions <- predict(rt_model, newdata = test_data_onehot)

rt_train_metrics <- calculate_metrics(train_data_onehot$`Total(Mg per ha per yr)`, rt_train_predictions)
rt_test_metrics <- calculate_metrics(test_data_onehot$`Total(Mg per ha per yr)`, rt_test_predictions)

# ---------------------------------------------------------
# MODEL 3: Support Vector Machine (SVM)
# ---------------------------------------------------------
svm_model <- svm(`Total(Mg per ha per yr)` ~ ., data = train_data_onehot)
summary(svm_model)

svm_train_predictions <- predict(svm_model, newdata = train_data_onehot)
svm_test_predictions <- predict(svm_model, newdata = test_data_onehot)

svm_train_metrics <- calculate_metrics(train_data_onehot$`Total(Mg per ha per yr)`, svm_train_predictions)
svm_test_metrics <- calculate_metrics(test_data_onehot$`Total(Mg per ha per yr)`, svm_test_predictions)

# ---------------------------------------------------------
# MODEL 4: Random Forest
# ---------------------------------------------------------
rf_model <- randomForest(
  x = train_data_onehot[, -which(names(train_data_onehot) == "Total(Mg per ha per yr)")],
  y = train_data_onehot$`Total(Mg per ha per yr)`
)

rf_train_predictions <- predict(rf_model, newdata = train_data_onehot)
rf_test_predictions <- predict(rf_model, newdata = test_data_onehot)

rf_train_metrics <- calculate_metrics(train_data_onehot$`Total(Mg per ha per yr)`, rf_train_predictions)
rf_test_metrics <- calculate_metrics(test_data_onehot$`Total(Mg per ha per yr)`, rf_test_predictions)

# ---------------------------------------------------------
# RESULTS DATAFRAME
# ---------------------------------------------------------
results <- data.frame(
  Model = c("Linear Regression", "SVM", "Random Forest", "Regression Tree"),
  Train_R2 = c(lr_train_metrics$R_squared, svm_train_metrics$R_squared, rf_train_metrics$R_squared, rt_train_metrics$R_squared),
  Test_R2 = c(lr_test_metrics$R_squared, svm_test_metrics$R_squared, rf_test_metrics$R_squared, rt_test_metrics$R_squared),
  Train_MAE = c(lr_train_metrics$MAE, svm_train_metrics$MAE, rf_train_metrics$MAE, rt_train_metrics$MAE),
  Test_MAE = c(lr_test_metrics$MAE, svm_test_metrics$MAE, rf_test_metrics$MAE, rt_test_metrics$MAE),
  Train_RMSE = c(lr_train_metrics$RMSE, svm_train_metrics$RMSE, rf_train_metrics$RMSE, rt_train_metrics$RMSE),
  Test_RMSE = c(lr_test_metrics$RMSE, svm_test_metrics$RMSE, rf_test_metrics$RMSE, rt_test_metrics$RMSE)
)

print(results)