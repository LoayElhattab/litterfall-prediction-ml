# 1. Loading Libraries
library(VIM)
library(caret)

# 2. Imputation Setup
# Remove rows with nulls in Trap Size (small fraction)
dataset_15 <- dataset[!is.na(dataset$`Trap size(mm)`), ]

# Impute primary features (K=7 determined as optimal in report)
dataset_6.7.8.9.15 <- kNN(
  dataset_15,
  variable = c("Age(year)", "DBH(cm)", "Height(m)", "Density(trees per ha)"),
  k = 7
)

# Impute target-related secondary features
dataset_6.7.8.9.10.11.12.15 <- kNN(
  dataset_6.7.8.9.15,
  variable = c(
    "Leaf(Mg per ha per yr)",
    "Branch(Mg per ha per yr)",
    "Reproduction and Others(Mg per ha per yr)"
  ),
  k = 7,
  dist_var = c(
    "Leaf(Mg per ha per yr)",
    "Branch(Mg per ha per yr)",
    "Reproduction and Others(Mg per ha per yr)",
    "Trap size(mm)"
  )
)

# Clean up imputation flag columns created by kNN
imputed_dataset <- dataset_6.7.8.9.10.11.12.15[, -c(17, 19, 20, 21, 22, 23, 18)]

# 3. Data Transformation (Yeo-Johnson to fix skewness)
transform_yeojohnson <- function(dataset, cols){
  preprocessor <- preProcess(dataset[, cols], method = "YeoJohnson")
  dataset[, cols] <- predict(preprocessor, dataset[, cols])
  return(dataset)
}
imputed_transformed_dataset <- transform_yeojohnson(imputed_dataset, numerical_columns)

# 4. Data Encoding (One-Hot)
encode_onehot <- function(dataset) {
  encoded_dataset <- dataset
  
  forest_type <- model.matrix(~ `Forest type` - 1, data = dataset)
  colnames(forest_type) <- c("Forest type: Broadleaf", "Forest type: Mixed", "Forest type: Needleleaf")
  
  stand_origin <- model.matrix(~ `Stand origin` - 1, data = dataset)
  colnames(stand_origin) <- c("Stand origin: Natural", "Stand origin: Planted", "Stand origin: Primary", "Stand origin: Secondary")
  
  encoded_dataset <- cbind(encoded_dataset, forest_type, stand_origin)
  encoded_dataset$`Forest type` <- NULL
  encoded_dataset$`Stand origin` <- NULL
  
  return(encoded_dataset)
}

final_dataset_onehot <- encode_onehot(imputed_transformed_dataset)
summary(final_dataset_onehot)