packages <- c(
  "caret", "ggplot2", "dplyr", "corrplot",
  "Metrics", "car", "e1071", "tidyr"
)

for (pkg in packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
    library(pkg, character.only = TRUE)
  }
}

url <- "https://drive.google.com/uc?export=download&id=13AKg27UEoIErD9xA9JO8rWBdQ1dzHlAt"
data <- read.csv(url, stringsAsFactors = FALSE)
cat("Dataset loaded successfully from Google Drive!\n")
cat("\nREGRESSION MODEL - Predicting Global Sales\n\n")

cat("Dataset Shape:\n")
cat("Rows:", nrow(data), "\n")
cat("Columns:", ncol(data), "\n\n")

cat("First 6 rows of data:\n")
print(head(data))

cat("\nData Structure:\n")
str(data)

cat("\nSummary Statistics:\n")
print(summary(data))

categorical_cols <- names(data)[sapply(data, function(x) is.character(x) | is.factor(x))]
numerical_cols <- names(data)[sapply(data, is.numeric)]

cat("\nCategorical Features:", paste(categorical_cols, collapse = ", "), "\n")
cat("Numerical Features:", paste(numerical_cols, collapse = ", "), "\n")

cat("\nMissing Values:\n")
missing_vals <- colSums(is.na(data))
print(missing_vals[missing_vals > 0])
cat("Total missing values:", sum(is.na(data)), "\n")

cat("\nTarget Variable (Global_Sales) Statistics:\n")
cat("Mean:", mean(data$Global_Sales, na.rm = TRUE), "\n")
cat("Median:", median(data$Global_Sales, na.rm = TRUE), "\n")
cat("Std Dev:", sd(data$Global_Sales, na.rm = TRUE), "\n")
cat("Min:", min(data$Global_Sales, na.rm = TRUE), "\n")
cat("Max:", max(data$Global_Sales, na.rm = TRUE), "\n")

ggplot(data, aes(x = Global_Sales)) +
  geom_histogram(bins = 50, fill = "steelblue", color = "white") +
  labs(title = "Distribution of Global Sales",
       x = "Global Sales (Millions)", y = "Frequency") +
  theme_minimal()

ggplot(data %>% filter(Global_Sales > 0),
       aes(x = log10(Global_Sales))) +
  geom_histogram(bins = 50, fill = "darkgreen", color = "white") +
  labs(title = "Log10(Global Sales Distribution)",
       x = "Log10(Global Sales)", y = "Frequency") +
  theme_minimal()

ggplot(data %>% filter(!is.na(Genre)),
       aes(x = Genre, y = Global_Sales, fill = Genre)) +
  geom_boxplot() +
  coord_cartesian(ylim = c(0, 5)) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

ggplot(data, aes(y = Global_Sales)) +
  geom_boxplot(fill = "tomato") +
  theme_minimal()

data$User_Score_Num <- suppressWarnings(as.numeric(data$User_Score))

ggplot(data %>% filter(!is.na(Critic_Score)),
       aes(Critic_Score, Global_Sales)) +
  geom_point(alpha = 0.3, color = "darkblue") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  coord_cartesian(ylim = c(0, 10)) +
  theme_minimal()

ggplot(data %>% filter(!is.na(User_Score_Num)),
       aes(User_Score_Num, Global_Sales)) +
  geom_point(alpha = 0.3, color = "darkgreen") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  coord_cartesian(ylim = c(0, 10)) +
  theme_minimal()

data_num <- data %>%
  select(NA_Sales, EU_Sales, JP_Sales, Other_Sales,
         Global_Sales, Critic_Score, Critic_Count,
         User_Count, Year_of_Release) %>%
  mutate(across(everything(), as.numeric)) %>%
  na.omit()

corrplot(cor(data_num), method = "color", type = "upper",
         addCoef.col = "black", tl.srt = 45)

yearly_sales <- data %>%
  filter(!is.na(Year_of_Release),
         Year_of_Release >= 1990,
         Year_of_Release <= 2016) %>%
  group_by(Year_of_Release) %>%
  summarise(Avg_Sales = mean(Global_Sales),
            Total_Games = n())

ggplot(yearly_sales, aes(Year_of_Release, Avg_Sales)) +
  geom_line() +
  geom_point() +
  theme_minimal()

regional_sales <- data %>%
  summarise(
    NA_Sales = sum(NA_Sales, na.rm = TRUE),
    EU_Sales = sum(EU_Sales, na.rm = TRUE),
    JP_Sales = sum(JP_Sales, na.rm = TRUE),
    Other_Sales = sum(Other_Sales, na.rm = TRUE)
  ) %>%
  pivot_longer(cols = everything(),
               names_to = "Region",
               values_to = "Sales")

ggplot(regional_sales, aes(Region, Sales, fill = Region)) +
  geom_bar(stat = "identity") +
  theme_minimal() +
  theme(legend.position = "none")

df <- data %>% filter(!is.na(Global_Sales) & Global_Sales > 0)

df$User_Score <- suppressWarnings(as.numeric(df$User_Score))

num_cols <- c(
  "NA_Sales", "EU_Sales", "JP_Sales", "Other_Sales",
  "Critic_Score", "Critic_Count", "User_Score",
  "User_Count", "Year_of_Release"
)

for (col in num_cols) {
  df[[col]][is.na(df[[col]])] <- median(df[[col]], na.rm = TRUE)
}

handle_outliers <- function(x) {
  q1 <- quantile(x, 0.25)
  q3 <- quantile(x, 0.75)
  iqr <- q3 - q1
  x[x < (q1 - 1.5 * iqr)] <- q1 - 1.5 * iqr
  x[x > (q3 + 1.5 * iqr)] <- q3 + 1.5 * iqr
  x
}

sales_cols <- c("NA_Sales", "EU_Sales", "JP_Sales",
                "Other_Sales", "Global_Sales")

for (col in sales_cols) {
  df[[col]] <- handle_outliers(df[[col]])
}

df$Genre <- as.factor(df$Genre)

df$Platform_Category <- case_when(
  df$Platform %in% c("Wii","WiiU","DS","3DS","GBA","GC","N64","NES","SNES","GB") ~ "Nintendo",
  df$Platform %in% c("PS","PS2","PS3","PS4","PSP","PSV") ~ "PlayStation",
  df$Platform %in% c("X360","XB","XOne") ~ "Xbox",
  df$Platform == "PC" ~ "PC",
  TRUE ~ "Other"
)

df$Platform_Category <- as.factor(df$Platform_Category)
df$Rating <- as.factor(df$Rating)

df$Global_Sales_Log <- log1p(df$Global_Sales)

df$Game_Age <- 2016 - df$Year_of_Release
df$Total_Reviews <- df$Critic_Count + df$User_Count
df$Avg_Score <- (df$Critic_Score + (df$User_Score * 10)) / 2

model_features <- c(
  "Genre", "Platform_Category", "Critic_Score", "User_Score",
  "Critic_Count", "User_Count", "Year_of_Release",
  "Game_Age", "Total_Reviews", "Avg_Score", "Global_Sales"
)

df_model <- df %>%
  select(any_of(model_features)) %>%
  na.omit()

set.seed(123)
trainIndex <- createDataPartition(df_model$Global_Sales, p = 0.7, list = FALSE)
trainData <- df_model[trainIndex, ]
testData <- df_model[-trainIndex, ]

model_lm <- lm(
  Global_Sales ~ Genre + Platform_Category + Critic_Score + User_Score +
    Critic_Count + User_Count + Year_of_Release +
    Game_Age + Total_Reviews + Avg_Score,
  data = trainData
)

summary(model_lm)

pred <- predict(model_lm, testData)
pred[pred < 0] <- 0

actual <- testData$Global_Sales

rmse <- sqrt(mean((actual - pred)^2))
mae <- mean(abs(actual - pred))
r2 <- 1 - sum((actual - pred)^2) / sum((actual - mean(actual))^2)
cat("\nRegression Performance Metrics:\n")
cat("RMSE:", round(rmse, 4), "\n")
cat("MAE :", round(mae, 4), "\n")
cat("R²  :", round(r2, 4), "\n")

cat("RMSE:", rmse, "\n")
cat("MAE:", mae, "\n")
cat("R2:", r2, "\n")

ggplot(data.frame(Actual = actual, Predicted = pred),
       aes(Actual, Predicted)) +
  geom_point(alpha = 0.5, color = "darkblue") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  theme_minimal()

residuals <- actual - pred

ggplot(data.frame(Residuals = residuals),
       aes(Residuals)) +
  geom_histogram(bins = 50, fill = "steelblue", color = "white") +
  theme_minimal()

ggplot(data.frame(Residuals = residuals),
       aes(sample = Residuals)) +
  stat_qq() +
  stat_qq_line() +
  theme_minimal()

cat("REGRESSION MODEL COMPLETE\n")
