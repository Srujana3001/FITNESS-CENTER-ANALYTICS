#installing and loading the packages
install.packages("car") 
install.packages("class")
install.packages("caret")
install.packages("Cubist")
install.packages("corrplot")
install.packages("cluster")
install.packages("dplyr")
install.packages("fastDummies")
install.packages("factoextra")
install.packages("forecast")
install.packages("ggplot2")
install.packages("gridExtra")  
install.packages("glmnet") 
install.packages("lubridate")
install.packages("neuralnet")
install.packages("plotly")
install.packages("rpart.plot")
install.packages("rpart")
install.packages("reshape2")
install.packages("stats")

library(car)  
library(caret)  
library(class)  
library(Cubist)  
library(corrplot)  
library(dplyr)  
library(factoextra)  
library(fastDummies)
library(forecast)
library(ggplot2)  
library(glmnet)  
library(gridExtra)  
library(lubridate)  
library(neuralnet)  
library(plotly)  
library(rpart)  
library(rpart.plot)  
library(reshape2)  
library(stats)  


#loading the given files into r
fit <- read.csv("C:/Users/sruja/Downloads/Fitness.csv")
str(fit)

#factoring the categorical
fit$Gender <- as.factor(fit$Gender)
fit$Workout_Type <- as.factor(fit$Workout_Type)
fit$Experience_Level <- factor(fit$Experience_Level, levels = c(1, 2, 3), ordered = TRUE)
str(fit)

#summarizing the dataset
summary(fit)


# Check for zero values in raw data
zero_counts <- sapply(fit, function(x) sum(x == 0, na.rm = TRUE))
zero_counts
colSums(is.na(fit))

#categorical data
cat_data <- select(fit, where(is.factor))
head(cat_data)

#numerical data
num_data <- select(fit, where(is.numeric))
head(num_data)


#exploring through histogram
cat_histogram <- function(data) {
  for (col in names(data)) {
    p <- ggplot(data, aes(x = .data[[col]])) +  
      geom_bar(fill = "purple", stat = "count") + 
      theme_minimal() +
      ggtitle(paste("Distribution of", col))
    
    print(p)
  }
}
cat_histogram(cat_data)

table(fit$Gender)
table(fit$Workout_Type)
table(fit$Experience_Level)


#histograms for each numeric data
for (col in names(num_data)) {
  p <- ggplot(num_data, aes_string(x = col)) + 
    geom_histogram(binwidth = 0.5, fill = "lightgreen", color = "black", alpha = 0.7) +
    labs(title = paste("Histogram of", col), x = col, y = "Frequency") +
    theme_minimal() +
    theme(plot.title = element_text(hjust = 0.5))
  
  print(p)  
}


# Calculating mean calories burned by workout type
calories <- aggregate(Calories_Burned ~ Workout_Type, data = fit, FUN = mean)


ggplot(calories, aes(x = Workout_Type, y = Calories_Burned, fill = Workout_Type)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("Cardio" = "maroon", "HIIT" ="purple", "Strength" = "lightgreen", "Yoga" = "orange")) +
  labs(title = "Avg Calories burned by workout type",
       x = "Workout Type",
       y = "Average Calories Burned") +
  theme_minimal()


ggplot(fit, aes(x = Workout_Frequency..days.week., 
                y = Session_Duration..hours., 
                fill = as.factor(Workout_Frequency..days.week.))) +
  geom_bar(stat = "identity")  +
  scale_fill_manual(values = c("2" = "maroon", "3" = "purple", "4" = "lightgreen", "5" = "orange")) +
  labs(title = "Session Duration by Workout Frequency",
       x = "Days per Week",
       y = "Session Duration (hours)") +
  theme_minimal()

#creating the age grouping for easy interpretation
fit$AgeGroup <- cut(fit$Age, 
                    breaks = c(17, 25, 35, 45, Inf),
                    labels = c("18-25", "26-35", "36-45", "45+"),
                    right = TRUE)  



#summarizing the data by age groups
rest_summary<-aggregate(fit$Resting_BPM, by = list(AgeGroup = fit$AgeGroup, Gender = fit$Gender), FUN = mean)
rest_plot <- ggplot(rest_summary, aes(x = AgeGroup, y = x, fill = Gender)) +
  geom_bar(stat = "identity", position = "dodge") +
  ggtitle("Average Resting BPM by Age Group and Gender") +
  xlab("Age Group") + ylab("Average Resting BPM") +
  theme_minimal()

max_summary <-aggregate(fit$Max_BPM, by = list(AgeGroup = fit$AgeGroup, Gender = fit$Gender), FUN = mean)
max_plot <-ggplot(max_summary, aes(x = AgeGroup, y = x, fill = Gender)) +
  geom_bar(stat = "identity", position = "dodge") +
  ggtitle("Average Maximum  BPM by Age Group and Gender") +
  xlab("Age Group") + ylab("Average maximum BPM") +
  theme_minimal()

avg_summary <-aggregate(fit$Avg_BPM, by = list(AgeGroup = fit$AgeGroup, Gender = fit$Gender), FUN = mean)
avg_plot<-ggplot(avg_summary, aes(x = AgeGroup, y = x, fill = Gender)) +
  geom_bar(stat = "identity", position = "dodge") +
  ggtitle("Average of average  BPM by Age Group and Gender") +
  xlab("Age Group") + ylab("Averages of average BPM") +
  theme_minimal()
grid.arrange(rest_plot, max_plot, avg_plot, ncol = 2)


#correlation matrix for the dataset
cor_matrix <- cor(fit[, sapply(fit, is.numeric)], use = "complete.obs")
print(cor_matrix)


#representing correlation matrix as a heatmap
heatmap(cor_matrix, 
        Rowv = NA, Colv = NA,  
        col = colorRampPalette(c("lightgreen", "white", "maroon"))(100), 
        scale = "none", 
        margins = c(10, 10), 
        main = "Correlation Heatmap")


# count of the workout frequency
table(fit$Workout_Frequency..days.week.)

# Average session duration per workout frequency
aggregate(fit$Session_Duration..hours., by = list(fit$Workout_Frequency..days.week.)
          , FUN = mean)

###########################################################################



fitCont <- select_if(fit, is.numeric)
str(fitCont)

targetDesc <- "Calories Burned"   

# Function to plot distributions and relationships
valueDist <- function(variable1) {
  
  #Scatter plot of the predictor vs. target variable
  scatterplot <- fit %>% ggplot(aes(x = .data[[variable1]], y = fit$Calories_Burned )) + 
    geom_point(color = "orange", alpha = 0.5) + 
    geom_smooth(method = "lm", color = "purple", se = FALSE) +  
    ggtitle(sprintf("%s vs. %s", variable1, targetDesc)) + 
    xlab(variable1) + ylab(targetDesc) + 
    theme(plot.title = element_text(face = "bold", hjust = 0.5), 
          axis.title.y = element_text(face = "bold", vjust = 3), 
          axis.title.x = element_text(face = "bold", vjust = -1),
          panel.background = element_blank())
  
  print(scatterplot)
}

# Ploting the distributions and relationships for numerical variables
for (col in names(fitCont[,-c(8)])) {
  print(valueDist(col))
}




########################################################################

# creating new features
fit <- fit %>%
  mutate(
    #BMI_CAT-Categorical version of BMI
    BMI_CAT = case_when(
      BMI < 18.5 ~ "Underweight",
      BMI >= 18.5 & BMI < 25 ~ "Normal",
      BMI >= 25 & BMI < 30 ~ "Overweight",
      BMI >= 30 ~ "Obese"
    ),
    
    #weight_to_height_ratio: Weight / Height
    weight_to_height_ratio = Weight..kg. / Height..m.,
    
    #heart_rate_range: Max_BPM - Resting_BPM
    heart_rate_range = Max_BPM - Resting_BPM,
    
    #heart_rate_reserve: Max_BPM - Avg_BPM
    heart_rate_reserve = Max_BPM - Avg_BPM,
    
    #heart_intensity_ratio: Avg_BPM / Max_BPM
    heart_intensity_ratio = Avg_BPM / Max_BPM,
    
    #calories_per_kg: Calories_Burned / Weight
    calories_per_kg = Calories_Burned / Weight..kg.,
    
    #workout_intensity_score: (Avg_BPM / Resting_BPM) * Session_Duration * Workout_Frequency
    workout_intensity_score = (Avg_BPM / Resting_BPM) * Session_Duration..hours. * Workout_Frequency..days.week.,
    
    #hydration_need_ratio: Water_Intake / Session_Duration
    hydration_need_ratio = Water_Intake..liters. / Session_Duration..hours.
  )

# View new features
str(fit)
fit$BMI_CAT <- as.factor(fit$BMI_CAT)
str(fit)


# Compute correlation matrix 
cor_matrix <- cor(fit %>% select(where(is.numeric)), use = "complete.obs")

# Set threshold 
threshold <- 0.7

# pairs of variables with correlations greater than 0.7 or else less than -0.7
strong_correlations <- which(abs(cor_matrix) > threshold & abs(cor_matrix) != 1, arr.ind = TRUE)

# variable names and correlation values
result <- data.frame(
  Var1 = rownames(cor_matrix)[strong_correlations[, 1]],
  Var2 = colnames(cor_matrix)[strong_correlations[, 2]],
  Correlation = cor_matrix[strong_correlations]
)

# Sorting each pair is in the same order
result_sorted <- result %>%
  mutate(pair = pmin(Var1, Var2), 
         pair_rev = pmax(Var1, Var2)) %>%
  distinct(pair, pair_rev, .keep_all = TRUE) %>%
  select(-pair, -pair_rev)
print(result_sorted)
 
#dropping columns with high correlation to eliminate multicolinearity
fit_new <- fit %>% select(-Weight..kg.,-Max_BPM,
                      -Avg_BPM,-Session_Duration..hours.,
                      -Workout_Frequency..days.week.,
                      -heart_rate_reserve)
#################################################################

#relavancy of new features with calories burned
numerical_vars <- sapply(fit_new, is.numeric)  
numerical_vars <- names(fit_new)[numerical_vars]  
numerical_vars <- numerical_vars[numerical_vars != "Calories_Burned"]  

for (var in numerical_vars) {
  plot <- ggplot(fit_new, aes_string(x = var, y = "Calories_Burned")) +
    geom_point(color = "darkgreen", alpha = 0.5) +
    geom_smooth(method = "lm", color = "maroon", se = FALSE) +
    labs(title = paste("Calories Burned vs.", var), 
         x = var, y = "Calories Burned") +
    theme_minimal()
  
  print(plot)
}

#################################################################

#performing anova test and correlation for dimension reduction
anova_result <- aov(Calories_Burned ~ Workout_Type + Gender + AgeGroup + BMI_CAT + Experience_Level,
                    data = fit_new)
summary(anova_result)

cor_matrix <- cor(fit_new[sapply(fit_new, is.numeric)], use = "complete.obs")
cor_with_calories <- sort(cor_matrix["Calories_Burned", ], decreasing = TRUE)
print(cor_with_calories)

#dropping columns with low correlation
fit_updated <- fit_new %>%
  select(-Height..m.,-BMI,-weight_to_height_ratio,-Resting_BPM,-heart_rate_range,
         -Age)

head(fit_updated)


#checking for multicolinearity
# Fit a linear model with all numeric predictors
lm_model <- lm(Calories_Burned ~ ., data = fit_updated[, sapply(fit_updated, is.numeric)])
summary(lm_model)

# Calculate VIF
vif_results <- vif(lm_model)
print(vif_results)


# Create dummy variables and remove the original categorical columns
fit_updated_dummies <- dummy_cols(fit_updated, select_columns = c("Gender", "Workout_Type","AgeGroup",
               "BMI_CAT","Experience_Level" ), remove_first_dummy = TRUE, remove_selected_columns = TRUE)

# View the updated dataset
head(fit_updated_dummies)


###########################################################################

# Set seed for reproducibility
set.seed(123)

# Create the initial split (70% training, 30% remaining)
train_index <- createDataPartition(fit_updated_dummies$Calories_Burned, p = 0.7, list = FALSE)
train_data <- fit_updated_dummies[train_index, ]
remaining_data <- fit_updated_dummies[-train_index, ]

# Further split the remaining 30% into 15% test and 15% holdout
test_index <- createDataPartition(remaining_data$Calories_Burned, p = 0.5, list = FALSE)
test_data <- remaining_data[test_index, ]
holdout_data <- remaining_data[-test_index, ]

# Check dataset sizes
cat("Training set:", nrow(train_data), "\n")
cat("Test set:", nrow(test_data), "\n")
cat("Holdout set:", nrow(holdout_data), "\n")
##############################################################

# Fit multiple linear regression model 1
mlr_model <- lm(Calories_Burned ~ ., data = train_data)
summary(mlr_model)

#predictions on the test set
test_predictions <- predict(mlr_model, newdata = test_data)
forecast::accuracy(test_predictions,test_data$Calories_Burned)
cor(test_predictions,test_data$Calories_Burned)

#forecast::accuracy(mlr_model$fitted.values,train_data$Calories_Burned)

plot_ly(x=mlr_model$fitted.values, y=mlr_model$residuals, type="scatter", mode="markers") %>%
  layout(title="LM: Fitted-values vs. Model-Residuals",
         xaxis=list(title="Fitted"), 
         yaxis = list(title="Residuals"))
    ########################################

#model2 improving model1 by step in backward direction
model2 <- step(mlr_model,k=2,direction = "backward")
summary(model2)

#predictions on the test set
test_predictions2 <- predict(model2, newdata = test_data)
forecast::accuracy(test_predictions2,test_data$Calories_Burned)
cor(test_predictions2,test_data$Calories_Burned)

#forecast::accuracy(model2$fitted.values,train_data$Calories_Burned)

#################################################################

#model3: Decision tree
tree_model <- rpart(Calories_Burned ~ ., data = train_data)
summary(tree_model)
rpart.plot(tree_model)

#predictions on the test data
tree_pred1 <- predict(tree_model, newdata = test_data)

summary(tree_pred1)
summary(test_data$Calories_Burned)

forecast::accuracy(tree_pred1,test_data$Calories_Burned)
cor(tree_pred1,test_data$Calories_Burned)


#########################################################

#Model 4: Improving model3 by  Cubist model
cubist_model <- cubist(x = train_data[, -which(names(train_data) == "Calories_Burned")], 
                       y = train_data$Calories_Burned)
summary(cubist_model)

#predictions on the test data
cubist_pred <- predict(cubist_model, newdata = test_data)
forecast::accuracy(cubist_pred,test_data$Calories_Burned)
cor(cubist_pred,test_data$Calories_Burned)

#################################################################

# Normalize the numeric features for applying neural network
normalize <- function(x) {
  return ((x - min(x)) / (max(x) - min(x)))
}

# Identify numeric columns in the fit_updated_dummies dataset
numeric_cols <- sapply(fit_updated_dummies, is.numeric)
fit_scaled <- fit_updated_dummies

# Applying  normalization 
fit_scaled[, numeric_cols] <- lapply(fit_scaled[, numeric_cols], normalize)

# View scaled dataset
head(fit_scaled)

#substituting all symbols with _ for making it compatible with neural network 
colnames(fit_scaled) <- gsub("\\.\\.", "_", colnames(fit_scaled))  
colnames(fit_scaled) <- gsub("\\.", "_", colnames(fit_scaled))     
colnames(fit_scaled) <- gsub("-", "_", colnames(fit_scaled))  
colnames(fit_scaled) <- gsub("\\+", "_", colnames(fit_scaled))  

##############################################################

# Set seed for reproducibility same as previous models
set.seed(123)

# First partition (70% training, 30% remaining)
train_index2 <- createDataPartition(fit_scaled$Calories_Burned, p = 0.7, list = FALSE)
training_set2 <- fit_scaled[train_index2, ]
remaining_set2 <- fit_scaled[-train_index2, ]

# Second partition (50% of remaining data for testing, 50% for holdout)
testing_index2 <- createDataPartition(remaining_set2$Calories_Burned, p = 0.5, list = FALSE)
testing_set2 <- remaining_set2[testing_index2, ]
holdout_set2 <- remaining_set2[-testing_index2, ]

# Check the dataset sizes to confirm the partition
cat("Training set2:", nrow(training_set2), "\n")
cat("Testing set2:", nrow(testing_set2), "\n")
cat("Holdout set2:", nrow(holdout_set2), "\n")
#######################################################


# Model 5 : neural network model
nn_model2 <- neuralnet(Calories_Burned ~ ., 
                       data = training_set2, 
                       linear.output = TRUE)  


summary(nn_model2)
dev.off()
plot(nn_model2)

#predictions on the test data
result <- compute(nn_model2,testing_set2)
cor(result$net.result,testing_set2$Calories_Burned)
y_pred2 <- result$net.result

# Ensure the predictions are in the original scale for better comparison
y_pred2_original <- y_pred2 * (max(fit_updated_dummies$Calories_Burned) - min(fit_updated_dummies$Calories_Burned)) + min(fit_updated_dummies$Calories_Burned)

# MAE and RMSE for nn_model2
mae2 <- mean(abs(y_pred2_original - testing_set2$Calories_Burned))
rmse2 <- sqrt(mean((y_pred2_original - testing_set2$Calories_Burned)^2))
cat("MAE for nn_model2:", mae2, "\n")
cat("RMSE for nn_model2:", rmse2, "\n")

 ##################################################

# model 6 : neural network model improved by hidden nodes 5
nn_model3 <- neuralnet(Calories_Burned ~ ., 
                       data = training_set2, 
                       linear.output = TRUE, hidden = 5)  


summary(nn_model3)
dev.off()
plot(nn_model3)

#predictions on the test data
result3 <- compute(nn_model3, testing_set2)

# Ensure the net.result is numeric
y_pred_scaled <- as.numeric(unlist(result3$net.result))

#Ensure the predictions are in the original scale for better comparison
y_pred_original <- y_pred_scaled * (max(fit_updated_dummies$Calories_Burned) - min(fit_updated_dummies$Calories_Burned)) + min(fit_updated_dummies$Calories_Burned)
cor(y_pred_original, testing_set2$Calories_Burned)

# MAE and RMSE for nn_model3
mae3 <- mean(abs(y_pred_original - testing_set2$Calories_Burned))
rmse3 <- sqrt(mean((y_pred_original - testing_set2$Calories_Burned)^2))
cat("MAE for nn_model3:", mae3, "\n")
cat("RMSE for nn_model3:", rmse3, "\n")

################################################################
cluster_feature <- fit[, c("Age", "Weight..kg.","Session_Duration..hours.", "Calories_Burned",
                           "Fat_Percentage", "Water_Intake..liters.",
                           "Workout_Frequency..days.week.", "Experience_Level")]


# View the selected features
head(cluster_feature)

# Create dummy variables for categorical features
cluster_feature <- dummy_cols(cluster_feature, 
                              select_columns = c("Experience_Level"), 
                              remove_first_dummy = TRUE,remove_selected_columns = TRUE)
head(cluster_feature)


#scaling for the cluster features
cf_norm <- as.data.frame(lapply(cluster_feature,scale))
str(cf_norm)

#######################################################################

#set seed for reproducibility of cluster kmeans clustering 
set.seed(321)
kmeans_clust<-kmeans(cf_norm,7)
kmeans_clust$size

#silhouette values of clusters and plots 
require(cluster)
dis = dist(cf_norm)
sil = silhouette(kmeans_clust$cluster, dis)
summary(sil)
plot(sil, col=c(1:length(kmeans_clust$size)), border= NA)

#elbow method for finding best k
wcss <- numeric(10) 
for (i in 1:10) {
  kmeans_clust <- kmeans(cf_norm, centers = i, nstart = 25)
  wcss[i] <- kmeans_clust$tot.withinss
}
plot(1:10, wcss, type = "b", pch = 19, frame = FALSE, 
     xlab = "Number of clusters", ylab = "WCSS",
     main = "Elbow Method")


#Clustering the best k=3 clusters
set.seed(321)
kmeans_clust<-kmeans(cf_norm,3)
kmeans_clust$size

#silhouette values of clusters and plots 
require(cluster)
dis = dist(cf_norm)
sil = silhouette(kmeans_clust$cluster, dis)
summary(sil)
plot(sil, col=c(1:length(kmeans_clust$size)), border= NA)
kmeans_clust$centers

# centroids for clusters
centroids <- kmeans_clust$centers  

# colors for barplot
myColors <- c("lightgreen", "brown", "blue", "red", "orange", "purple", "yellow", 
              "pink", "black", "violet")

barplot(t(centroids), beside = TRUE, 
        xlab = "Clusters", ylab = "Cluster Center Values", 
        col = myColors[1:ncol(centroids)],  
        legend.text = colnames(centroids),  
        args.legend = list(x = "topright", 
                       ncol = 4,   
                       cex = 0.5,
                       text.width = 4,
                       x.intersp = 0.2))  


############################################

# Hierarchical Clustering 
dist_matrix <- dist(cluster_feature)
hc <- hclust(dist_matrix, method = "complete")

#the dendrogram
plot(hc, main = "Dendrogram for Hierarchical Clustering", cex = 0.9)

#3 clusters formation
clusters_hc <- cutree(hc, k = 3)
cluster_feature$Cluster <- clusters_hc
table(cluster_feature$Cluster)

# silhouette width for cluster generated
silhouette_vals <- silhouette(clusters_hc, dist_matrix)
summary(silhouette_vals)
plot(silhouette_vals, main = "Silhouette Plot for Hierarchical Clustering",border= NA)

# Calculate the centroids of the clusters by using mean values of each feature
cluster_centroids <- aggregate(cluster_feature[, -which(names(cluster_feature) == "Cluster")], 
                               by = list(Cluster = cluster_feature$Cluster), 
                               FUN = mean)
print(cluster_centroids)


#reshaping centroids by melt  for plotting bar plots
centroids_melted <- melt(cluster_centroids, id.vars = "Cluster")
ggplot(centroids_melted, aes(x = variable, y = value, fill = factor(Cluster))) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Cluster Centroids Comparison", x = "Features", y = "Centroid Values", fill = "Cluster") +
  theme_minimal()
##############################################################
#Model selection and validation

# Make predictions on the holdout of cubist 
cubist_pred2 <- predict(cubist_model, newdata = holdout_data)
forecast::accuracy(cubist_pred2,holdout_data$Calories_Burned)
cor(cubist_pred2,holdout_data$Calories_Burned)

# Make predictions on the holdout of mlr2
test_predictions_new <- predict(model2, newdata = holdout_data)
forecast::accuracy(test_predictions_new,holdout_data$Calories_Burned)
cor(test_predictions_new,holdout_data$Calories_Burned)


