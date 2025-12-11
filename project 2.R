
# ------------------------------------------------------------
# 1) Load and Inspect Data
# ------------------------------------------------------------

library(tidyverse)
library(VIM)
library(FactoMineR)
library(factoextra)
library(cluster)
library(randomForest)
library(caret)
library(pROC)
library(rpart)
library(rpart.plot)
library(corrplot)
library(MASS)

# ------------------------------------------------------------
# 1) Load and Inspect Data
# ------------------------------------------------------------
df <- read.csv("Software_Mailing_List.csv",
               stringsAsFactors = FALSE)



# Drop sequence_number (ID column)
df <- df %>% dplyr::select(-sequence_number)

# Inspect structure
str(df)

summary(df)

head(df)

# Check missing values
colSums(is.na(df))
aggr(df, numbers = TRUE, sortVars = TRUE)

# ------------------------------------------------------------
# 2) Define Variable Types
# ------------------------------------------------------------
num_vars <- c("Freq", "Spending", "last_update_days_ago", "X1st_update_days_ago")

cat_vars <- c("US", "Gender.male", "Address_is_res", "Web.order", "Purchase",
              "source_a","source_b","source_c","source_d","source_e",
              "source_m","source_o","source_h","source_r","source_s",
              "source_t","source_u","source_p","source_x","source_w")

# Convert categorical variables to factors
df[cat_vars] <- lapply(df[cat_vars], as.factor)

# ------------------------------------------------------------
# 3) Distribution Plots — Categorical Variables
# ------------------------------------------------------------

# US
ggplot(df, aes(x = US)) +
  geom_bar(fill = "skyblue", color = "black") +
  geom_text(stat = "count", aes(label = ..count..), vjust = -0.3, size = 3.5) +
  labs(title = "Distribution of US", x = "US", y = "Count") +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# Gender.male
ggplot(df, aes(x = Gender.male)) +
  geom_bar(fill = "skyblue", color = "black") +
  geom_text(stat = "count", aes(label = ..count..), vjust = -0.3, size = 3.5) +
  labs(title = "Distribution of Gender.male", x = "Gender.male", y = "Count") +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# Address_is_res
ggplot(df, aes(x = Address_is_res)) +
  geom_bar(fill = "skyblue", color = "black") +
  geom_text(stat = "count", aes(label = ..count..), vjust = -0.3, size = 3.5) +
  labs(title = "Distribution of Address_is_res", x = "Address_is_res", y = "Count") +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# Web.order
ggplot(df, aes(x = Web.order)) +
  geom_bar(fill = "skyblue", color = "black") +
  geom_text(stat = "count", aes(label = ..count..), vjust = -0.3, size = 3.5) +
  labs(title = "Distribution of Web.order", x = "Web.order", y = "Count") +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# Purchase
ggplot(df, aes(x = Purchase)) +
  geom_bar(fill = "skyblue", color = "black") +
  geom_text(stat = "count", aes(label = ..count..), vjust = -0.3, size = 3.5) +
  labs(title = "Distribution of Purchase", x = "Purchase", y = "Count") +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# ------------------------------------------------------------
# 4) SOURCE VARIABLES (A–W)
# ------------------------------------------------------------

# You can run these one by one to get individual plots

ggplot(df, aes(x = source_a)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_a", x="source_a", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))

ggplot(df, aes(x = source_b)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_b", x="source_b", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))

ggplot(df, aes(x = source_c)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_c", x="source_c", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))

ggplot(df, aes(x = source_d)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_d", x="source_d", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))

ggplot(df, aes(x = source_e)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_e", x="source_e", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))

ggplot(df, aes(x = source_m)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_m", x="source_m", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))

ggplot(df, aes(x = source_o)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_o", x="source_o", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))

ggplot(df, aes(x = source_h)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_h", x="source_h", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))

ggplot(df, aes(x = source_r)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_r", x="source_r", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))

ggplot(df, aes(x = source_s)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_s", x="source_s", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))

ggplot(df, aes(x = source_t)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_t", x="source_t", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))

ggplot(df, aes(x = source_u)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_u", x="source_u", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))

ggplot(df, aes(x = source_p)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_p", x="source_p", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))

ggplot(df, aes(x = source_x)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_x", x="source_x", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))

ggplot(df, aes(x = source_w)) +
  geom_bar(fill="skyblue", color="black") +
  geom_text(stat="count", aes(label=..count..), vjust=-0.3, size=3.5) +
  labs(title="Distribution of source_w", x="source_w", y="Count") +
  theme_minimal(base_size=14) +
  theme(plot.title=element_text(face="bold", hjust=0.5))







# ------------------------------------------------------------
# 5A) Distribution Plots — Numerical Variables (Histograms)
# ------------------------------------------------------------

num_vars <- c("Freq", "Spending", "last_update_days_ago", "X1st_update_days_ago")

for (var in num_vars) {
  p <- ggplot(df, aes_string(x = var)) +
    geom_histogram(fill = "skyblue", color = "black", bins = 30) +
    labs(title = paste("Distribution of", var),
         x = var, y = "Frequency") +
    theme_minimal(base_size = 14) +
    theme(plot.title = element_text(face = "bold", hjust = 0.5))
  
  print(p)
}

which_max_freq <- names(which.max(table(df$Freq)))
which_max_freq

# ------------------------------------------------------------
# 5B) Boxplots — Numerical Variables
# ------------------------------------------------------------


for (var in num_vars) {
  p <- ggplot(df, aes(y = .data[[var]])) +
    geom_boxplot(fill = "lightgreen", color = "black") +
    labs(title = paste("Boxplot of", var),
         y = var, x = "") +
    theme_minimal(base_size = 14) +
    theme(plot.title = element_text(face = "bold", hjust = 0.5))
  
  print(p)
}






# ------------------------------------------------------------
# 6) Outlier Detection & Treatment
# ------------------------------------------------------------

# Z-score scaler function
z_score_scale <- function(x) {
  return( (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE) )
}

# Apply Z-score scaling to numeric variables
df_clean <- df
df_clean[num_vars] <- lapply(df_clean[num_vars], z_score_scale)

# ------------------------------------------------------------
# 7A) Distribution Plots (After Outlier Treatment)
# ------------------------------------------------------------

for (var in num_vars) {
  p <- ggplot(df_clean, aes_string(x = var)) +
    geom_histogram(fill = "skyblue", color = "black", bins = 30) +
    labs(title = paste("Distribution of", var, "(After Outlier Treatment)"),
         x = var, y = "Frequency") +
    theme_minimal(base_size = 14) +
    theme(plot.title = element_text(face = "bold", hjust = 0.5))
  
  print(p)
}


# ------------------------------------------------------------
# 7B) Boxplots (After Outlier Treatment)
# ------------------------------------------------------------

for (var in num_vars) {
  p <- ggplot(df_clean, aes_string(y = var)) +
    geom_boxplot(fill = "orange", color = "black", outlier.color = "red", width = 0.3) +
    labs(title = paste("Boxplot of", var, "(After Outlier Treatment)"),
         y = var, x = "") +
    theme_minimal(base_size = 14) +
    theme(plot.title = element_text(face = "bold", hjust = 0.5))
  
  print(p)
}




# ------------------------------------------------------------
# 8) Correlation Heatmap
# ------------------------------------------------------------
corr_data <- df_clean[num_vars]
corr_matrix <- cor(corr_data)
corrplot(corr_matrix, method = "color", addCoef.col = "black",
         title = "Correlation Heatmap (Cleaned Numeric Variables)")

# ------------------------------------------------------------
# 5) PCA on Scaled Numeric Data (≈80% variance)
# ------------------------------------------------------------
scaled_data <- scale(df_clean[num_vars])
pca_res <- PCA(scaled_data, graph = FALSE)

fviz_eig(pca_res, addlabels = TRUE, barfill = "steelblue",
         main = "PCA Scree Plot (First 2 PCs ≈ 80% Variance)")

pca_scores <- as.data.frame(pca_res$ind$coord[, 1:2])
colnames(pca_scores) <- c("PC1", "PC2")

fviz_pca_var(pca_res,
             col.var = "cos2",
             gradient.cols = c("lightblue", "blue", "darkblue")) +
  ggtitle("PCA Variable Contributions (Top 2 Components)")

# ------------------------------------------------------------
# 9) K-Means Clustering + Silhouette Analysis
# ------------------------------------------------------------
set.seed(123)
sil_values <- c()
for (k in 2:10) {
  km_model <- kmeans(pca_scores, centers = k, nstart = 25)
  sil <- silhouette(km_model$cluster, dist(pca_scores))
  sil_values <- c(sil_values, mean(sil[, 3]))
}
sil_df <- data.frame(K = 2:10, Avg_Silhouette = sil_values)


ggplot(sil_df, aes(x = K, y = Avg_Silhouette)) +
  geom_line(color = "blue") +
  geom_point(size = 4, color = "red") +
  geom_text(aes(label = round(Avg_Silhouette, 3)), vjust = -0.5, size = 4) +
  labs(title = "Average Silhouette Width by Number of Clusters (K)",
       x = "Number of Clusters (K)", y = "Average Silhouette Width") +
  theme_minimal(base_size = 14)

optimal_k <- sil_df$K[which.max(sil_df$Avg_Silhouette)]
cat("\nOptimal K:", optimal_k, "\n")

km_final <- kmeans(pca_scores, centers = optimal_k, nstart = 25)
fviz_silhouette(silhouette(km_final$cluster, dist(pca_scores))) +
  labs(title = paste("Silhouette Plot for K-Means (K =", optimal_k, ")"))



# Visualize K-means clusters on PCA components
fviz_cluster(km_final, data = pca_scores,
             geom = "point",
             ellipse.type = "norm",
             main = paste("K-Means Clusters (K =", km_final$centers %>% nrow(), ")"),
             palette = "jco")

# ------------------------------------------------------------
# 10) Hierarchical Clustering Silhouette
# ------------------------------------------------------------
hc <- hclust(dist(pca_scores), method = "ward.D2")
hc_clusters <- cutree(hc, k = optimal_k)
fviz_silhouette(silhouette(hc_clusters, dist(pca_scores))) +
  labs(title = paste("Silhouette Plot for Hierarchical Clustering (K =", optimal_k, ")"))

# ------------------------------------------------------------
# 11) Cluster Profiling
# ------------------------------------------------------------
df_clustered <- df_clean %>% mutate(cluster = factor(km_final$cluster))
df_clustered %>%
  group_by(cluster) %>%
  summarise(across(all_of(num_vars), mean, .names = "{col}_mean"))


# ------------------------------------------------------------
# 12) Feature Selection: Stepwise Regression + Random Forest
# ------------------------------------------------------------
library(MASS)
library(randomForest)

set.seed(123)

# Ensure Purchase is a factor with proper levels
df_clean$Purchase <- factor(df_clean$Purchase, levels = c(0, 1), labels = c("no", "yes"))
colSums(is.na(df_clean))
df_clean <- dplyr::select(df_clean, -Spending)


# ------------------------------------------------------------
# 1) Random Forest Variable Importance
# ------------------------------------------------------------
rf_model <- randomForest(Purchase ~ ., data = df_clean, ntree = 500, importance = TRUE)

# Plot importance
varImpPlot(rf_model, main = "Random Forest Variable Importance")

# Top 10 important features
cat("\n Top 10 Features by Random Forest Importance:\n")
print(head(importance(rf_model)[order(importance(rf_model)[, "MeanDecreaseGini"],
                                      decreasing = TRUE), ], 10))




colSums(is.na(df_clean))


set.seed(123)
library(caret)

# Step 1: Create Training (60%) and Temp (40%) sets
trainIndex <- createDataPartition(df_clean$Purchase, p = 0.6, list = FALSE)
trainData <- df_clean[trainIndex, ]
tempData  <- df_clean[-trainIndex, ]

# Step 2: Split Temp (40%) into Validation (20%) and Test (20%)
set.seed(123)
validIndex <- createDataPartition(tempData$Purchase, p = 0.5, list = FALSE)
validData  <- tempData[validIndex, ]
testData   <- tempData[-validIndex, ]

# Step 3: Confirm proportions (stratified balance)
round(prop.table(table(df_clean$Purchase)), 3)
round(prop.table(table(trainData$Purchase)), 3)
round(prop.table(table(validData$Purchase)), 3)
round(prop.table(table(testData$Purchase)), 3)





# Logistic Regression
glm_model <- glm(Purchase ~ ., data = trainData, family = binomial)

# Predict on validation data
glm_pred <- predict(glm_model, validData, type = "response")
glm_pred_class <- ifelse(glm_pred > 0.5, "yes", "no") %>% factor(levels = c("no", "yes"))

# Confusion Matrix
confusionMatrix(glm_pred_class, validData$Purchase, positive = "yes")



library(rpart)
library(rpart.plot)

# Train Decision Tree
tree_model <- rpart(Purchase ~ ., data = trainData, method = "class", cp = 0.01)

# Visualize the tree
rpart.plot(tree_model, main = "Decision Tree for Purchase Prediction")

# Predict on validation data
tree_pred <- predict(tree_model, validData, type = "class")

# Confusion Matrix
confusionMatrix(tree_pred, validData$Purchase, positive = "yes")




library(randomForest)

set.seed(123)
rf_model <- randomForest(Purchase ~ ., data = trainData, ntree = 500, mtry = 5, importance = TRUE)

# Predict on validation data
rf_pred <- predict(rf_model, validData)

# Confusion Matrix
confusionMatrix(rf_pred, validData$Purchase, positive = "yes")






library(caret)
set.seed(123)

# Define 10-fold cross-validation
ctrl <- trainControl(
  method = "cv",
  number = 10,
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final"
)



set.seed(123)
glm_cv <- train(
  Purchase ~ ., data = trainData,
  method = "glm",
  family = "binomial",
  metric = "ROC",
  trControl = ctrl
)

glm_cv



glm_pred <- predict(glm_cv, testData)
confusionMatrix(glm_pred, testData$Purchase, positive = "yes")




set.seed(123)
tree_cv <- train(
  Purchase ~ ., data = trainData,
  method = "rpart",
  metric = "ROC",
  trControl = ctrl,
  tuneLength = 10
)

# Visualize best tree
library(rpart.plot)
rpart.plot(tree_cv$finalModel, main = "Decision Tree (10-fold CV)")

# Predict & Confusion Matrix
tree_pred <- predict(tree_cv, testData)
confusionMatrix(tree_pred, testData$Purchase, positive = "yes")





set.seed(123)
rf_cv <- train(
  Purchase ~ ., data = trainData,
  method = "rf",
  metric = "ROC",
  trControl = ctrl,
  tuneLength = 5,
  importance = TRUE
)

rf_cv


# Predict & Confusion Matrix
rf_pred <- predict(rf_cv, testData)
confusionMatrix(rf_pred, testData$Purchase, positive = "yes")


