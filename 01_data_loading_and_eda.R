# 1. Loading Libraries
library(readxl)
library(dplyr)
library(ggplot2)

# 2. Data Loading
starter_dataset <- read_excel("Total annual litterfall SI.xlsx")
summary(starter_dataset)

# 3. Data Type Correction (Character to Numeric Coercion)
# Columns parsed as char due to "NA" strings are fixed here
char_to_num_cols = c(8, 9, 10, 11, 12, 13, 14, 18)
starter_dataset[, char_to_num_cols] = apply(starter_dataset[, char_to_num_cols], 2, function(x) as.numeric(as.character(x)))

# 4. Removing Unnecessary Columns
dataset = subset(starter_dataset, select = -c(ID, site, Source))
dataset$`Measurement interval` <- NULL

# Reorder columns to put Target Variable at the end
dataset <- dataset[, c(
  "Latitude", "Longitude", "Altitude(m)", "MAT", "MAP(mm)", 
  "Age(year)", "DBH(cm)", "Height(m)", "Density(trees per ha)", 
  "Leaf(Mg per ha per yr)", "Branch(Mg per ha per yr)", 
  "Reproduction and Others(Mg per ha per yr)", "Forest type", 
  "Trap size(mm)", "Stand origin", "Total(Mg per ha per yr)"
)]

# 5. Nulls and Garbage Values Check
missing_values <- colSums(is.na(dataset))
total_cells <- prod(dim(dataset))
total_missing <- sum(missing_values)

percentage_missing <- (total_missing / total_cells) * 100
print(percentage_missing)

percentage_missing_per_column <- (missing_values / nrow(dataset)) * 100
print(percentage_missing_per_column)

# Check categorical features for garbage values
for (i in names(dataset %>% select_if(is.character))) {
  print(table(dataset[[i]]))
  cat(rep("***", 25), "\n")
}

# 6. Plotting Functions (EDA)
numerical_columns <- names(dataset)[sapply(dataset, is.numeric)]

# Histograms
plot_histogram <- function(dataset, cols) {
  par(mfcol = c(2,4))
  for (col in cols) {
    min_val <- floor(min(dataset[[col]], na.rm = TRUE))
    max_val <- ceiling(max(dataset[[col]], na.rm = TRUE))
    interval <- max(1, (max_val - min_val) / 20)
    hist(
      dataset[[col]], 
      xlab = col, 
      main = paste("Histogram of", col), 
      breaks = seq(min_val, max_val, by=interval)
    )
  }
}
plot_histogram(dataset, numerical_columns)

# Boxplots
plot_boxplot <- function(dataset, cols) {
  par(mfcol = c(2,4))
  for (col in cols) {
    boxplot(dataset[[col]], main = paste("Boxplot of", col))
    rug(dataset[[col]], side=2)
  }
}
plot_boxplot(dataset, numerical_columns)

# Correlation Heatmap
plot_correlation_heatmap <- function(dataset) {
  numeric_dataset <- dataset[, sapply(dataset, is.numeric)]
  correlation_matrix <- cor(numeric_dataset, use = "complete.obs")
  heatmap(correlation_matrix, symm=TRUE)
}
plot_correlation_heatmap(dataset)