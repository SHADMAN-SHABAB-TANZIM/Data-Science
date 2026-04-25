packages <- c("caret","rpart","rpart.plot","ggplot2",
              "dplyr","GGally","corrplot","e1071")

for(p in packages){
  if(!require(p, character.only = TRUE)){
    install.packages(p, repos="https://cloud.r-project.org")
    library(p, character.only = TRUE)
  }
}
url <- "https://drive.google.com/uc?id=13AKg27UEoIErD9xA9JO8rWBdQ1dzHlAt"
data <- read.csv(url, stringsAsFactors = FALSE)

cat("Rows:", nrow(data), "\n")
cat("Columns:", ncol(data), "\n")

# Preview data and structure
head(data)
str(data)
summary(data)

categorical_cols <- names(data)[sapply(data, function(x) is.character(x) | is.factor(x))]
numerical_cols <- names(data)[sapply(data, is.numeric)]

print(categorical_cols)
print(numerical_cols)

# Check missing values
missing_vals <- colSums(is.na(data))
print(missing_vals[missing_vals > 0])

print(table(data$Rating, useNA = "ifany"))

ggplot(data %>% filter(!is.na(Rating)),
       aes(x = Rating, fill = Rating)) +
  geom_bar() +
  theme_minimal() +
  theme(legend.position = "none")

# Genre frequency visualization
ggplot(data %>% filter(!is.na(Genre)),
       aes(x = Genre, fill = Genre)) +
  geom_bar() +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

# Global sales distribution by rating
ggplot(data %>% filter(!is.na(Rating)),
       aes(x = Rating, y = Global_Sales, fill = Rating)) +
  geom_boxplot() +
  coord_cartesian(ylim = c(0, 5)) +
  theme_minimal()

# Critic score distribution
ggplot(data %>% filter(!is.na(Critic_Score)),
       aes(x = Critic_Score)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  theme_minimal()

# NA sales outlier detection
ggplot(data %>% filter(!is.na(NA_Sales)),
       aes(y = NA_Sales)) +
  geom_boxplot(fill = "tomato") +
  theme_minimal()

# Convert user score to numeric
data$User_Score_Num <- as.numeric(data$User_Score)

# Relationship between critic score and user score
ggplot(data %>% filter(!is.na(Critic_Score) & !is.na(User_Score_Num)),
       aes(x = Critic_Score, y = User_Score_Num)) +
  geom_point(alpha = 0.5, color = "darkblue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  theme_minimal()

# Correlation analysis of numerical features
data_num <- data %>%
  select(NA_Sales, EU_Sales, JP_Sales, Other_Sales, Global_Sales,
         Critic_Score, Critic_Count, User_Count) %>%
  na.omit()

corrplot(cor(data_num), method = "color", type = "upper",
         addCoef.col = "black", tl.col = "black", tl.srt = 45)

# Rating distribution across genres
ggplot(data %>% filter(!is.na(Rating) & !is.na(Genre)),
       aes(x = Genre, fill = Rating)) +
  geom_bar(position = "fill") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Filter valid rating classes
df <- data %>% filter(!is.na(Rating))
df <- df %>% filter(Rating %in% c("E","E10+","T","M"))

# Median imputation for numerical features
num_cols <- c("NA_Sales","EU_Sales","JP_Sales","Other_Sales",
              "Global_Sales","Critic_Score","Critic_Count",
              "User_Count","Year_of_Release")

for(col in num_cols){
  df[[col]][is.na(df[[col]])] <- median(df[[col]], na.rm = TRUE)
}

# Handle missing user scores
df$User_Score <- as.numeric(df$User_Score)
df$User_Score[is.na(df$User_Score)] <-
  median(df$User_Score, na.rm = TRUE)

# Platform grouping for feature engineering
df$Platform_Group <- ifelse(df$Platform %in%
                              c("Wii","WiiU","DS","3DS","GBA","GC",
                                "N64","NES","SNES","GB"), "Nintendo",
                            ifelse(df$Platform %in%
                                     c("PS","PS2","PS3","PS4","PSP","PSV"),
                                   "PlayStation",
                                   ifelse(df$Platform %in%
                                            c("X360","XB","XOne"),
                                          "Xbox",
                                          ifelse(df$Platform == "PC",
                                                 "PC","Other"))))

# Convert categorical variables to factors
df$Platform_Group <- as.factor(df$Platform_Group)
df$Genre <- as.factor(df$Genre)
df$Rating <- as.factor(df$Rating)

# Final dataset for modeling
model_data <- df %>%
  select(Rating, Genre, Platform_Group, NA_Sales, EU_Sales,
         JP_Sales, Global_Sales, Critic_Score,
         User_Score, Critic_Count, User_Count)

# Train-test split
set.seed(123)
index <- createDataPartition(model_data$Rating, p = 0.7, list = FALSE)
train <- model_data[index, ]
test <- model_data[-index, ]

# Decision Tree classification model
model <- rpart(Rating ~ ., data = train, method = "class",
               control = rpart.control(cp = 0.01, maxdepth = 10))

# Prediction on test data
pred <- predict(model, test, type = "class")

# Model evaluation using confusion matrix
conf_mat <- confusionMatrix(pred, test$Rating)
cat("Accuracy:", conf_mat$overall["Accuracy"], "\n")
cat("Precision (macro avg):", mean(conf_mat$byClass[,"Precision"], na.rm = TRUE), "\n")
cat("Recall (macro avg):", mean(conf_mat$byClass[,"Recall"], na.rm = TRUE), "\n")
cat("F1-score (macro avg):", mean(conf_mat$byClass[,"F1"], na.rm = TRUE), "\n")
print(conf_mat)

# Visualize decision tree
rpart.plot(model, extra = 104,
           box.palette = "RdYlGn", shadow.col = "gray")

# Feature importance visualization
importance <- model$variable.importance
importance_df <- data.frame(Variable = names(importance),
                            Importance = importance)

ggplot(importance_df,
       aes(x = reorder(Variable, Importance),
           y = Importance, fill = Importance)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  theme_minimal()
