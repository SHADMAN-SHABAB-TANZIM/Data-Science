packages <- c("ggplot2","dplyr","cluster","factoextra","corrplot","tidyr")

for(p in packages){
  if(!require(p, character.only = TRUE)){
    install.packages(p, repos = "https://cloud.r-project.org")
    library(p, character.only = TRUE)
  }
}

url <- "https://drive.google.com/uc?export=download&id=13AKg27UEoIErD9xA9JO8rWBdQ1dzHlAt"
data <- read.csv(url, stringsAsFactors = FALSE)

cat("Rows:", nrow(data), "\n")
cat("Columns:", ncol(data), "\n")

head(data)
str(data)
summary(data)

# identify categorical and numerical features
categorical_cols <- names(data)[sapply(data, function(x) is.character(x) | is.factor(x))]
numerical_cols <- names(data)[sapply(data, is.numeric)]
cat("Categorical:", paste(categorical_cols, collapse = ", "), "\n")
cat("Numerical:", paste(numerical_cols, collapse = ", "), "\n")

# missing value analysis
missing_vals <- colSums(is.na(data))
print(missing_vals[missing_vals > 0])

# global sales distribution
ggplot(data, aes(x = Global_Sales)) +
  geom_histogram(bins = 50, fill = "steelblue", color = "white") +
  theme_minimal()

# critic score distribution
ggplot(data %>% filter(!is.na(Critic_Score)),
       aes(x = Critic_Score)) +
  geom_histogram(bins = 30, fill = "darkgreen", color = "white") +
  theme_minimal()

# global sales by genre
ggplot(data %>% filter(!is.na(Genre)),
       aes(x = Genre, y = Global_Sales, fill = Genre)) +
  geom_boxplot() +
  coord_cartesian(ylim = c(0, 3)) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

# outlier detection
ggplot(data, aes(y = Global_Sales)) +
  geom_boxplot(fill = "tomato") +
  theme_minimal()

# regional sales relationship
ggplot(data, aes(x = NA_Sales, y = EU_Sales)) +
  geom_point(alpha = 0.3, color = "darkblue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  coord_cartesian(xlim = c(0, 5), ylim = c(0, 3)) +
  theme_minimal()

# critic score vs global sales
data$User_Score_Num <- suppressWarnings(as.numeric(data$User_Score))
ggplot(data %>% filter(!is.na(Critic_Score)),
       aes(x = Critic_Score, y = Global_Sales)) +
  geom_point(alpha = 0.3, color = "purple") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  coord_cartesian(ylim = c(0, 5)) +
  theme_minimal()

# correlation analysis
data_num <- data %>%
  select(NA_Sales, EU_Sales, JP_Sales, Other_Sales,
         Global_Sales, Critic_Score, Critic_Count, User_Count) %>%
  mutate(across(everything(), as.numeric)) %>%
  na.omit()

corrplot(cor(data_num), method = "color", type = "upper",
         addCoef.col = "black", tl.col = "black", tl.srt = 45)

# data preprocessing
df <- data %>% filter(!is.na(Global_Sales) & Global_Sales > 0)

# convert to numeric (critical fix)
df$User_Score <- suppressWarnings(as.numeric(df$User_Score))
df$Year_of_Release <- suppressWarnings(as.numeric(df$Year_of_Release))

num_cols <- c("NA_Sales","EU_Sales","JP_Sales","Other_Sales",
              "Global_Sales","Critic_Score","Critic_Count",
              "User_Score","User_Count","Year_of_Release")

for(col in num_cols){
  df[[col]][is.na(df[[col]])] <- median(df[[col]], na.rm = TRUE)
}

# outlier handling using iqr
handle_outliers <- function(x){
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  x[x < q1 - 1.5 * iqr] <- q1 - 1.5 * iqr
  x[x > q3 + 1.5 * iqr] <- q3 + 1.5 * iqr
  x
}

sales_cols <- c("NA_Sales","EU_Sales","JP_Sales","Other_Sales","Global_Sales")
df[sales_cols] <- lapply(df[sales_cols], handle_outliers)

# encode categorical variables
df$Genre <- as.factor(df$Genre)

df$Platform_Category <- case_when(
  df$Platform %in% c("Wii","WiiU","DS","3DS","GBA","GC","N64","NES","SNES","GB") ~ "Nintendo",
  df$Platform %in% c("PS","PS2","PS3","PS4","PSP","PSV") ~ "PlayStation",
  df$Platform %in% c("X360","XB","XOne") ~ "Xbox",
  df$Platform == "PC" ~ "PC",
  TRUE ~ "Other"
)

df$Platform_Category <- as.factor(df$Platform_Category)

# feature engineering
df$NA_Sales_Ratio <- df$NA_Sales / (df$Global_Sales + 0.01)
df$EU_Sales_Ratio <- df$EU_Sales / (df$Global_Sales + 0.01)
df$JP_Sales_Ratio <- df$JP_Sales / (df$Global_Sales + 0.01)
df$Avg_Score <- (df$Critic_Score + df$User_Score * 10) / 2
df$Score_Diff <- df$Critic_Score - df$User_Score * 10
df$Game_Age <- 2016 - df$Year_of_Release

# prepare data for clustering
clustering_features <- c("NA_Sales","EU_Sales","JP_Sales","Other_Sales",
                         "Critic_Score","User_Score",
                         "Critic_Count","User_Count")

df_cluster <- df %>%
  select(all_of(clustering_features)) %>%
  na.omit()

df_scaled <- scale(df_cluster)
colMeans(df_scaled)

# k-means clustering
set.seed(123)
wss <- sapply(1:10, function(k)
  kmeans(df_scaled, centers = k, nstart = 25)$tot.withinss)

ggplot(data.frame(k = 1:10, wss = wss),
       aes(k, wss)) +
  geom_line() +
  geom_point() +
  theme_minimal()

set.seed(123)
km_model <- kmeans(df_scaled, centers = 4, nstart = 25)
df_cluster$Cluster <- as.factor(km_model$cluster)

# model evaluationlibrary(cluster)
dist_matrix <- dist(df_scaled)
sil <- silhouette(km_model$cluster, dist_matrix)
avg_sil <- mean(sil[, 3])

cat("\nClustering Evaluation:\n")
cat("Average Silhouette Score:", round(avg_sil, 4), "\n")

fviz_silhouette(sil)

fviz_cluster(km_model, data = df_scaled,
             geom = "point",
             ellipse.type = "convex",
             ggtheme = theme_minimal())

# cluster profiling
cluster_profile <- df_cluster %>%
  group_by(Cluster) %>%
  summarise(
    Count = n(),
    Avg_NA_Sales = mean(NA_Sales),
    Avg_EU_Sales = mean(EU_Sales),
    Avg_JP_Sales = mean(JP_Sales),
    Avg_Critic_Score = mean(Critic_Score),
    Avg_User_Score = mean(User_Score)
  )

print(cluster_profile)
