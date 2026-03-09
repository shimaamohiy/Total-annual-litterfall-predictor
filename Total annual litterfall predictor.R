myfile <- read.csv("C:/Users/workstation/Downloads/Total annual litterfall SI.csv", na.strings = "")

head(myfile)
names(myfile)
myfile <- subset(myfile, select = -c(ID, Source, Measurement.interval, Longitude,Trap.size.mm.))
names(myfile)
str(myfile)

n_before <- nrow(myfile)
num_cols <- c("Age.year.", "DBH.cm.", "Height.m.", "Density.trees.per.ha.",
"Leaf.Mg.per.ha.per.yr.", "Branch.Mg.per.ha.per.yr.","Reproduction.and.Others.Mg.per.ha.per.yr.")
myfile[num_cols] <- lapply(myfile[num_cols], function(x) as.numeric(trimws(x)))

cols <- c("Age.year.","DBH.cm.", "Height.m.", "Density.trees.per.ha.", 
          "Leaf.Mg.per.ha.per.yr.", "Branch.Mg.per.ha.per.yr.", 
          "Reproduction.and.Others.Mg.per.ha.per.yr.")
myfile <- myfile[rowSums(is.na(myfile[, cols])) <= 4, ]
n_after <- nrow(myfile)
cat("Number of rows removed:", n_before - n_after, "\n")

library(dplyr)
library(ggplot2)
library(corrplot)

cap_outliers <- function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  lower <- Q1 - 1.5 * IQR
  upper <- Q3 + 1.5 * IQR
  x[x < lower] <- lower
  x[x > upper] <- upper
  return(x)
}

myfile <- myfile %>%
  group_by(Forest.type) %>%
  mutate(
    DBH.cm. = ifelse(is.na(DBH.cm.), mean(DBH.cm., na.rm = TRUE), DBH.cm.),
    Height.m. = ifelse(is.na(Height.m.), mean(Height.m., na.rm = TRUE), Height.m.),
    Density.trees.per.ha. = ifelse(is.na(Density.trees.per.ha.),mean(Density.trees.per.ha., na.rm = TRUE), 
    Density.trees.per.ha.),
    Age.year. = ifelse(is.na(Age.year.), median(Age.year., na.rm = TRUE), Age.year.)
  ) %>%
  ungroup()

myfile <- myfile %>%
  mutate(Stand.origin = case_when(
    Stand.origin == "Natural"   ~ 3,
    Stand.origin == "Primary"   ~ 2,
    Stand.origin == "Secondary" ~ 1,
    Stand.origin == "Planted"   ~ 0,
    TRUE ~ NA_real_
  ))

forest.t <- model.matrix(~ Forest.type - 1, data = myfile)
myfile <- cbind(myfile, forest.t)

myfile <- myfile %>%
  mutate(
    DBH.cm. = cap_outliers(DBH.cm.),
    Height.m. = cap_outliers(Height.m.),
    Density.trees.per.ha. = cap_outliers(Density.trees.per.ha.)
  )

myfile <- subset(myfile, select = -c(Forest.type))

names(myfile)[names(myfile) == "Forest.typeBroadleaf forest"] <- "Forest.type_Broadleaf"
names(myfile)[names(myfile) == "Forest.typeMixed forest"] <- "Forest.type_Mixed"
names(myfile)[names(myfile) == "Forest.typeNeedleleaf forest"] <- "Forest.type_Needleleaf"

#new features
myfile$canopy_index <- myfile$Height.m. * myfile$Density.trees.per.ha.
myfile$climate_index <- myfile$MAT * myfile$MAP.mm.
myfile$tree_size <- myfile$DBH.cm. * myfile$Height.m.
myfile$leaf_branch_ratio <- with(myfile, ifelse(Branch.Mg.per.ha.per.yr. == 0, 
NA,Leaf.Mg.per.ha.per.yr. / Branch.Mg.per.ha.per.yr.))
myfile <- subset(myfile, select = -c(Leaf.Mg.per.ha.per.yr.,Branch.Mg.per.ha.per.yr.,
Reproduction.and.Others.Mg.per.ha.per.yr.))

colSums(is.na(myfile))

# Correlation matrix
numeric_data <- myfile[, sapply(myfile, is.numeric)]
cor_matrix <- cor(numeric_data, use = "pairwise.complete.obs")

# Visualize correlation
corrplot(cor_matrix,
         method = "color",
         type = "upper",
         tl.col = "black",
         tl.cex = 0.6,
         title = "Correlation Matrix of Features",
         mar = c(0, 0, 2, 0))

# Visualizations
cat("\nGenerating exploratory visualizations...\n")

# 1. Tree size vs Total litterfall
ggplot(myfile, aes(x = tree_size, y = Total.Mg.per.ha.per.yr.)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "lm", color = "black", se = TRUE) +
  labs(title = "Effect of Tree Size on Total Litterfall",
       x = "Tree Size (DBH × Height)",
       y = "Total Litterfall (Mg/ha/yr)") +
  theme_minimal()

# 2. Climate index vs Total litterfall
ggplot(myfile, aes(x = climate_index, y = Total.Mg.per.ha.per.yr.)) +
  geom_point(alpha = 0.6, color = "darkgreen") +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  labs(title = "Climate Index vs Total Litterfall",
       x = "Climate Index (MAT × MAP)",
       y = "Total Litterfall (Mg/ha/yr)") +
  theme_minimal()

# 3. Stand origin effect
ggplot(myfile, aes(x = factor(Stand.origin), y = Total.Mg.per.ha.per.yr.)) +
  geom_boxplot(fill = "skyblue", alpha = 0.7) +
  labs(title = "Effect of Stand Origin on Total Litterfall",
       x = "Stand Origin (0=Planted, 1=Secondary, 2=Primary, 3=Natural)",
       y = "Total Litterfall (Mg/ha/yr)") +
  theme_minimal()

myfile_clean <- myfile[!is.na(myfile$Total.Mg.per.ha.per.yr.), ]

features_to_use <- c("Latitude", "Altitude.m.", "MAT", "MAP.mm.", 
                     "Age.year.", "DBH.cm.", "Height.m.", 
                     "Density.trees.per.ha.", "Stand.origin",
                     "Forest.type_Broadleaf", "Forest.type_Mixed", 
                     "Forest.type_Needleleaf",
                     "canopy_index", "climate_index", "tree_size")


# Create modeling dataset
modeling_data <- myfile_clean[, c(features_to_use, "Total.Mg.per.ha.per.yr.")]
modeling_data <- na.omit(modeling_data)

cat("\nFinal dataset dimensions:", dim(modeling_data), "\n")
cat("Features used:", length(features_to_use), "\n")

# TRAIN-TEST SPLIT
set.seed(123)
train_size <- floor(0.75 * nrow(modeling_data))
train_indices <- sample(seq_len(nrow(modeling_data)), size = train_size)

train_data <- modeling_data[train_indices, ]
test_data <- modeling_data[-train_indices, ]

cat("\nTraining set size:", nrow(train_data), "\n")
cat("Testing set size:", nrow(test_data), "\n")

cat("\nMODEL 1: MULTIPLE LINEAR REGRESSION\n")

# Build the model
lm_model <- lm(Total.Mg.per.ha.per.yr. ~ ., data = train_data)

cat("\nModel Summary:\n")
summary(lm_model)

# Make predictions
lm_predictions <- predict(lm_model, newdata = test_data)

# Calculate performance metrics
lm_rmse <- sqrt(mean((test_data$Total.Mg.per.ha.per.yr. - lm_predictions)^2))
lm_mae <- mean(abs(test_data$Total.Mg.per.ha.per.yr. - lm_predictions))
lm_r2 <- cor(test_data$Total.Mg.per.ha.per.yr., lm_predictions)^2

cat("\nLinear Regression Performance:\n")
cat("RMSE:", round(lm_rmse, 3), "\n")
cat("MAE:", round(lm_mae, 3), "\n")
cat("R-squared:", round(lm_r2, 3), "\n")

# Visualization
plot_data <- data.frame(
  Actual = test_data$Total.Mg.per.ha.per.yr.,
  Predicted = lm_predictions
)
ggplot(plot_data, aes(x = Actual, y = Predicted)) +
  geom_point(alpha = 0.6, color = "blue") +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  labs(title = "Linear Regression: Actual vs Predicted",
       x = "Actual Litterfall (Mg/ha/yr)",
       y = "Predicted Litterfall (Mg/ha/yr)") +
  theme_minimal()

cat("\n MODEL 2: DECISION TREE \n")

if(!require(rpart)) install.packages("rpart")
if(!require(rpart.plot)) install.packages("rpart.plot")
library(rpart)
library(rpart.plot)

# Build decision tree model
tree_model <- rpart(Total.Mg.per.ha.per.yr. ~ ., data = train_data, method = "anova",
 control = rpart.control(cp = 0.01, minsplit = 20))

cat("\nDecision Tree Summary:\n")
print(tree_model)

rpart.plot(tree_model, 
           main = "Decision Tree for Litterfall Prediction",
           box.palette = "RdYlGn",
           shadow.col = "gray",
           nn = TRUE)
tree_predictions <- predict(tree_model, newdata = test_data)

# Calculate performance metrics
tree_rmse <- sqrt(mean((test_data$Total.Mg.per.ha.per.yr. - tree_predictions)^2))
tree_mae <- mean(abs(test_data$Total.Mg.per.ha.per.yr. - tree_predictions))
tree_r2 <- cor(test_data$Total.Mg.per.ha.per.yr., tree_predictions)^2

cat("\nDecision Tree Performance:\n")
cat("RMSE:", round(tree_rmse, 3), "\n")
cat("MAE:", round(tree_mae, 3), "\n")
cat("R-squared:", round(tree_r2, 3), "\n")

# Visualization
plot_data_tree <- data.frame(
  Actual = test_data$Total.Mg.per.ha.per.yr.,
  Predicted = tree_predictions
)

ggplot(plot_data_tree, aes(x = Actual, y = Predicted)) +
  geom_point(alpha = 0.6, color = "darkgreen") +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  labs(title = "Decision Tree: Actual vs Predicted",
       x = "Actual Litterfall (Mg/ha/yr)",
       y = "Predicted Litterfall (Mg/ha/yr)") +
  theme_minimal()

cat("\n MODEL 3: RANDOM FOREST \n")

if(!require(randomForest)) install.packages("randomForest")
library(randomForest)

rf_model <- randomForest(Total.Mg.per.ha.per.yr. ~ ., 
 data = train_data,ntree = 500,importance = TRUE,na.action = na.omit)

cat("\nRandom Forest Summary:\n")
print(rf_model)

varImpPlot(rf_model, 
           main = "Variable Importance in Random Forest",
           pch = 19,
           col = "steelblue")

# Make predictions
rf_predictions <- predict(rf_model, newdata = test_data)

# Calculate performance metrics
rf_rmse <- sqrt(mean((test_data$Total.Mg.per.ha.per.yr. - rf_predictions)^2))
rf_mae <- mean(abs(test_data$Total.Mg.per.ha.per.yr. - rf_predictions))
rf_r2 <- cor(test_data$Total.Mg.per.ha.per.yr., rf_predictions)^2

cat("\nRandom Forest Performance:\n")
cat("RMSE:", round(rf_rmse, 3), "\n")
cat("MAE:", round(rf_mae, 3), "\n")
cat("R-squared:", round(rf_r2, 3), "\n")

# Visualization
plot_data_rf <- data.frame(
  Actual = test_data$Total.Mg.per.ha.per.yr.,
  Predicted = rf_predictions
)

ggplot(plot_data_rf, aes(x = Actual, y = Predicted)) +
  geom_point(alpha = 0.6, color = "purple") +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  labs(title = "Random Forest: Actual vs Predicted",
       x = "Actual Litterfall (Mg/ha/yr)",
       y = "Predicted Litterfall (Mg/ha/yr)") +
  theme_minimal()

cat("\n MODEL 4: GRADIENT BOOSTING MACHINE\n")

if(!require(gbm)) install.packages("gbm")
library(gbm)
gbm_model <- gbm(Total.Mg.per.ha.per.yr. ~ .,  data = train_data, distribution = "gaussian", 
 n.trees = 1000, interaction.depth = 4, shrinkage = 0.01, n.minobsinnode = 10,      
cv.folds = 5, verbose = FALSE)

best_iter <- gbm.perf(gbm_model, method = "cv", plot.it = TRUE)
cat("\nOptimal number of trees:", best_iter, "\n")

importance_df <- summary(gbm_model,  n.trees = best_iter,
 plotit = TRUE, main = "Variable Importance in GBM")

# Make predictions
gbm_predictions <- predict(gbm_model, newdata = test_data,n.trees = best_iter)

# Calculate performance metrics
gbm_rmse <- sqrt(mean((test_data$Total.Mg.per.ha.per.yr. - gbm_predictions)^2))
gbm_mae <- mean(abs(test_data$Total.Mg.per.ha.per.yr. - gbm_predictions))
gbm_r2 <- cor(test_data$Total.Mg.per.ha.per.yr., gbm_predictions)^2

cat("\nGradient Boosting Performance:\n")
cat("RMSE:", round(gbm_rmse, 3), "\n")
cat("MAE:", round(gbm_mae, 3), "\n")
cat("R-squared:", round(gbm_r2, 3), "\n")

# Visualization
plot_data_gbm <- data.frame(
  Actual = test_data$Total.Mg.per.ha.per.yr.,
  Predicted = gbm_predictions
)

ggplot(plot_data_gbm, aes(x = Actual, y = Predicted)) +
  geom_point(alpha = 0.6, color = "darkorange") +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  labs(title = "Gradient Boosting: Actual vs Predicted",
       x = "Actual Litterfall (Mg/ha/yr)",
       y = "Predicted Litterfall (Mg/ha/yr)") +
  theme_minimal()

cat("\n MODEL COMPARISON \n")

# Create comparison dataframe
model_comparison <- data.frame(
  Model = c("Linear Regression", "Decision Tree", "Random Forest", "Gradient Boosting"),
  RMSE = c(lm_rmse, tree_rmse, rf_rmse, gbm_rmse),
  MAE = c(lm_mae, tree_mae, rf_mae, gbm_mae),
  R_squared = c(lm_r2, tree_r2, rf_r2, gbm_r2)
)

print(model_comparison)

# Visualize model comparison
library(tidyr)

# RMSE Comparison
ggplot(model_comparison, aes(x = Model, y = RMSE, fill = Model)) +
  geom_bar(stat = "identity") +
  labs(title = "Model Comparison: RMSE",
       y = "Root Mean Squared Error") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

# R-squared Comparison
ggplot(model_comparison, aes(x = Model, y = R_squared, fill = Model)) +
  geom_bar(stat = "identity") +
  labs(title = "Model Comparison: R-squared",
       y = "R-squared Value") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")


cat("\n FEATURE IMPORTANCE ANALYSIS\n")

# Compare Random Forest and GBM variable importance
rf_importance <- importance(rf_model)
rf_importance_df <- data.frame(
  Feature = rownames(rf_importance),
  Importance = rf_importance[, "%IncMSE"],
  Model = "Random Forest"
)

gbm_importance_df <- data.frame(
  Feature = importance_df$var,
  Importance = importance_df$rel.inf,
  Model = "Gradient Boosting"
)

combined_importance <- rbind(rf_importance_df, gbm_importance_df)

ggplot(combined_importance, aes(x = reorder(Feature, Importance), 
                                y = Importance, 
                                fill = Model)) +
  geom_bar(stat = "identity", position = "dodge") +
  coord_flip() +
  labs(title = "Feature Importance Comparison",
       x = "Feature",
       y = "Importance") +
  theme_minimal()

cat("\nTESTING DIFFERENT FEATURE COMBINATIONS \n")

# Test 1: Only climate and location features
features_climate <- c("Latitude", "Altitude.m.", "MAT", "MAP.mm.", "climate_index")
test1_data <- modeling_data[, c(features_climate, "Total.Mg.per.ha.per.yr.")]
test1_train <- test1_data[train_indices, ]
test1_test <- test1_data[-train_indices, ]

model_test1 <- lm(Total.Mg.per.ha.per.yr. ~ ., data = test1_train)
pred_test1 <- predict(model_test1, test1_test)
rmse_test1 <- sqrt(mean((test1_test$Total.Mg.per.ha.per.yr. - pred_test1)^2))

cat("\nTest 1 - Climate features only RMSE:", round(rmse_test1, 3), "\n")

# Test 2: Only tree characteristics
features_tree <- c("Age.year.", "DBH.cm.", "Height.m.", "Density.trees.per.ha.", 
                   "tree_size", "canopy_index")
test2_data <- modeling_data[, c(features_tree, "Total.Mg.per.ha.per.yr.")]
test2_train <- test2_data[train_indices, ]
test2_test <- test2_data[-train_indices, ]

model_test2 <- lm(Total.Mg.per.ha.per.yr. ~ ., data = test2_train)
pred_test2 <- predict(model_test2, test2_test)
rmse_test2 <- sqrt(mean((test2_test$Total.Mg.per.ha.per.yr. - pred_test2)^2))

cat("Test 2 - Tree characteristics only RMSE:", round(rmse_test2, 3), "\n")

cat("Test 3 - All features RMSE:", round(lm_rmse, 3), "\n")

cat("\n FINAL SUMMARY \n")

best_model <- model_comparison$Model[which.min(model_comparison$RMSE)]
best_rmse <- min(model_comparison$RMSE)
best_r2 <- model_comparison$R_squared[which.min(model_comparison$RMSE)]

cat("\nBest performing model:", best_model, "\n")
cat("Best RMSE:", round(best_rmse, 3), "\n")
cat("Best R-squared:", round(best_r2, 3), "\n")

cat("\n PROJECT COMPLETE\n")
cat("\nKey Findings:\n")
cat("1. The dataset contains", nrow(modeling_data), "complete observations\n")
cat("2. Total of", length(features_to_use), "features were used for modeling\n")
cat("3.", best_model, "achieved the best performance\n")
cat("4. Climate and tree characteristics both contribute to litterfall prediction\n")

save(lm_model, tree_model, rf_model, gbm_model, model_comparison,
file = "litterfall_models.RData")
cat("\nModels saved to 'litterfall_models.RData'\n")