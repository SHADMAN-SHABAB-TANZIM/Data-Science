library(readr)
library(dplyr)
library(ggplot2)
library(corrplot)
library(reshape2)
library(e1071)
library(caret)
library(lattice)

# LOAD DATASET (GOOGLE DRIVE)
dSet <- "https://drive.google.com/uc?export=download&id=1TnCqUsGZwokSRHF-vLnBFMKCBcue7--8"
dataset <- read_csv(dSet)

cat("\n--- FIRST 6 ROWS ---\n")
print(head(dataset))

cat("\nRows:", nrow(dataset), "\n")
cat("Columns:", ncol(dataset), "\n")

cat("\n--- STRUCTURE ---\n")
str(dataset)

# convert character columns to factors
dataset <- dataset %>% mutate(across(where(is.character), as.factor))

# IDENTIFY NUMERIC & CATEGORICAL
numeric_data <- names(select_if(dataset, is.numeric))
categorical_data <- names(select_if(dataset, is.factor))

cat("\nNumeric columns:\n")
print(numeric_data)

cat("\nCategorical columns:\n")
print(categorical_data)

# MODE FUNCTION
m <- function(v) {
  v <- v[!is.na(v)]
  if (length(v) == 0) return(NA)
  u <- unique(v)
  u[which.max(tabulate(match(v, u)))]
}

# DESCRIPTIVE STATISTICS
cat("\n--- MEAN ---\n")
print(sapply(dataset[numeric_data], mean, na.rm = TRUE))

cat("\n--- MEDIAN ---\n")
print(sapply(dataset[numeric_data], median, na.rm = TRUE))

cat("\n--- MODE ---\n")
print(sapply(dataset[numeric_data], m))

cat("\n--- SD ---\n")
print(sapply(dataset[numeric_data], sd, na.rm = TRUE))

cat("\n--- MIN ---\n")
print(sapply(dataset[numeric_data], min, na.rm = TRUE))

cat("\n--- MAX ---\n")
print(sapply(dataset[numeric_data], max, na.rm = TRUE))

cat("\n--- COUNT ---\n")
print(sapply(dataset[numeric_data], function(x) sum(!is.na(x))))

# HISTOGRAMS
for (col in numeric_data) {
  print(
    ggplot(dataset, aes(x = .data[[col]])) +
      geom_histogram(bins = 30, fill = "blue", color = "black") +
      ggtitle(paste("Histogram of", col))
  )
}

# BOX PLOTS
num_c <- numeric_data[sapply(dataset[numeric_data], function(x) length(unique(x)) > 5)]

for (col in num_c) {
  print(
    ggplot(dataset, aes(y = .data[[col]])) +
      geom_boxplot(fill = "orange") +
      ggtitle(paste("Boxplot of", col))
  )
}

# BAR PLOTS (CATEGORICAL)
for (col in categorical_data) {
  print(
    ggplot(dataset, aes(x = .data[[col]])) +
      geom_bar(fill = "purple") +
      ggtitle(paste("Frequency of", col))
  )
}

# CORRELATION MATRIX
if (length(numeric_data) > 1) {
  cor_matrix <- cor(dataset[numeric_data], use = "complete.obs")
  corrplot(cor_matrix, method = "color")
}

# SCATTER PLOT (LIMITED)
if (length(numeric_data) >= 2) {
  print(pairs(dataset[numeric_data][1:min(5, length(numeric_data))]))
}

# BOX PLOT: NUMERIC vs CATEGORICAL
for (cat_col in categorical_data) {
  for (num_col in numeric_data) {
    print(
      ggplot(dataset, aes(x = .data[[cat_col]], y = .data[[num_col]])) +
        geom_boxplot(fill = "cyan") +
        ggtitle(paste("Boxplot:", num_col, "vs", cat_col))
    )
  }
}

# SKEWNESS
cat("\n--- SKEWNESS ---\n")
print(sapply(dataset[numeric_data], skewness, na.rm = TRUE))

# OUTLIER DETECTION (BEFORE)
cat("\n--- OUTLIERS BEFORE INSERTING ---\n")
for (col in numeric_data) {
  Q1 <- quantile(dataset[[col]], 0.25, na.rm = TRUE)
  Q3 <- quantile(dataset[[col]], 0.75, na.rm = TRUE)
  IQR_val <- Q3 - Q1
  count <- sum(dataset[[col]] < (Q1 - 1.5 * IQR_val) |
                 dataset[[col]] > (Q3 + 1.5 * IQR_val), na.rm = TRUE)
  print(paste(col, ":", count))
}

# INSERT MISSING VALUES
set.seed(101)
for (col in numeric_data) dataset[[col]][sample.int(nrow(dataset), 5)] <- NA
for (col in categorical_data) dataset[[col]][sample.int(nrow(dataset), 3)] <- NA

cat("\n--- MISSING VALUES AFTER INSERTING ---\n")
print(colSums(is.na(dataset)))

# INSERT OUTLIERS
for (col in numeric_data) {
  idx_high <- sample.int(nrow(dataset), 1)
  idx_low <- sample.int(nrow(dataset), 1)
  
  dataset[[col]][idx_high] <- dataset[[col]][idx_high] * 10
  dataset[[col]][idx_low]  <- dataset[[col]][idx_low] * -5
}

cat("\n--- AFTER INSERTING OUTLIERS ---\n")
print(summary(dataset[numeric_data]))

# HANDLE MISSING VALUES
for (col in numeric_data) {
  dataset[[col]][is.na(dataset[[col]])] <- mean(dataset[[col]], na.rm = TRUE)
}

for (col in categorical_data) {
  mode_val <- m(dataset[[col]])
  dataset[[col]][is.na(dataset[[col]])] <- mode_val
}

cat("\n--- MISSING VALUES AFTER CLEANING ---\n")
print(colSums(is.na(dataset)))

# OUTLIER CAPPING
for (col in numeric_data) {
  Q1 <- quantile(dataset[[col]], 0.25)
  Q3 <- quantile(dataset[[col]], 0.75)
  IQR_val <- Q3 - Q1
  lower <- Q1 - 1.5 * IQR_val
  upper <- Q3 + 1.5 * IQR_val
  dataset[[col]] <- pmax(pmin(dataset[[col]], upper), lower)
}

cat("\n--- SUMMARY AFTER CAPPING ---\n")
print(summary(dataset[numeric_data]))

# DUMMY ENCODING
dummy <- dummyVars(" ~ .", data = dataset)
encoded_data <- as.data.frame(predict(dummy, newdata = dataset))

cat("\n--- ENCODED SAMPLE ---\n")
print(head(encoded_data))

# SCALING
scaled_data <- as.data.frame(scale(encoded_data))

cat("\n--- SCALED SAMPLE ---\n")
print(head(scaled_data))

# FEATURE SELECTION BY CORRELATION
scaled_data <- scaled_data[, colSums(is.na(scaled_data)) == 0]

if (ncol(scaled_data) > 1) {
  cor_matrix2 <- cor(scaled_data)
  high_corr <- findCorrelation(cor_matrix2, cutoff = 0.80)
  cat("\nHighly correlated feature indices removed:\n")
  print(high_corr)
  
  if (length(high_corr) > 0) {
    selected_data <- scaled_data[, -high_corr, drop = FALSE]
  } else {
    selected_data <- scaled_data
  }
} else {
  selected_data <- scaled_data
  cat("\nNot enough features for correlation-based selection. Using all features.\n")
}

cat("\n--- FINAL SELECTED DATASET SAMPLE ---\n")
print(head(selected_data))
