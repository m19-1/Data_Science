# Install ggplot2 if not already installed
if(!require(ggplot2)) {
  install.packages("ggplot2")
  library(ggplot2)
}

# Load dataset (update path if needed)
df <- read.csv("C:/Users/Monisha/Downloads/heart (1).csv")

# 1. Compute mean, median, variance for one numeric column (e.g., age)
if ("age" %in% names(df)) {
  col <- df$age
  cat("Mean of age:", mean(col, na.rm = TRUE), "\n")
  cat("Median of age:", median(col, na.rm = TRUE), "\n")
  cat("Variance of age:", var(col, na.rm = TRUE), "\n")
} else {
  # If 'age' not available, use first numeric column
  num_cols <- sapply(df, is.numeric)
  first_col <- df[, num_cols][, 1]
  colname <- names(df[, num_cols])[1]
  
  cat("Mean of", colname, ":", mean(first_col, na.rm = TRUE), "\n")
  cat("Median of", colname, ":", median(first_col, na.rm = TRUE), "\n")
  cat("Variance of", colname, ":", var(first_col, na.rm = TRUE), "\n")
}

# 2. Create ggplot bar chart
cat_cols <- names(df)[sapply(df, is.factor) | sapply(df, is.character)]

if (length(cat_cols) > 0) {
  first_cat <- cat_cols[1]
  ggplot(df, aes_string(x = first_cat)) +
    geom_bar(fill = "skyblue", color = "black") +
    theme_minimal() +
    labs(title = paste("Bar Chart of", first_cat), x = first_cat, y = "Count")
} else {
  num_colname <- names(df[, sapply(df, is.numeric)])[1]
  ggplot(df, aes_string(x = num_colname)) +
    geom_histogram(bins = 20, fill = "skyblue", color = "black") +
    theme_minimal() +
    labs(title = paste("Histogram of", num_colname), x = num_colname, y = "Frequency")
}
