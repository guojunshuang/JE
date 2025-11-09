library(MASS)
library(randomForest)
library(caret)
library(ggplot2)

setwd("../data/")
JE <- read_excel("For_regression.xlsx", sheet = 1)
JE <- as.data.frame(JE)
JE <- na.omit(JE)

set.seed(123)
train_index <- createDataPartition(JE$Y, p = 0.7, list = FALSE)
train_data <- JE[train_index, ]
test_data <- JE[-train_index, ]

ctrl <- trainControl(
  method = "cv",
  number = 10,
  verboseIter = TRUE,
  summaryFunction = defaultSummary
)


tuneGrid <- expand.grid(.mtry = seq(2, ncol(train_data) - 1, by = 2))
set.seed(123)

rf_model <- train(
  x = train_data[, 2:5],  
  y = train_data$Y,        
  method = "rf",
  metric = "RMSE",
  trControl = ctrl,
  tuneGrid = tuneGrid,
  ntree = 500
)
print(rf_model)
best_mtry <- rf_model$bestTune$mtry


ntree_values <- c(100, 200, 300, 500, 700, 1000) 
oob_errors <- sapply(ntree_values, function(nt) {
  model <- randomForest(
    x = train_data[, 2:5],  
    y = train_data$Y,        
    data = train_data,
    mtry = best_mtry,
    ntree = nt
  )
  min(model$mse)
})
best_ntree <- ntree_values[which.min(oob_errors)]

set.seed(123)
final_model <- randomForest(
  x = train_data[, 2:5],  
  y = train_data$Y,        
  data = train_data,
  mtry = best_mtry,
  ntree = best_ntree,
  importance = TRUE
)
print(final_model)


importance_df <- as.data.frame(importance(final_model))
importance_df$Variable <- rownames(importance_df)
plot1 <- ggplot(importance_df, aes(x = reorder(Variable, `%IncMSE`), y = `%IncMSE`)) +
  geom_bar(stat = "identity", fill = "steelblue", alpha = 0.8) +
  coord_flip() +
  labs(title = "RF variable importance", x = "", y = "Importance score") +
  theme_minimal()
jpeg(filename = "RF variable importance.jpeg",width = 4800,
     height = 2400,units = "px",bg="white",res=600)
print(plot1)
dev.off()

predictions <- predict(final_model, test_data)
metrics <- postResample(pred = predictions, obs = test_data$Y)
print(metrics)

residuals <- test_data$Y - predictions 
mae <- mean(abs(residuals)) 

non_zero_idx <- test_data$Y != 0
mape <- mean(abs(residuals[non_zero_idx] / test_data$Y[non_zero_idx])) * 100


results <- data.frame(
  Actual = test_data$Y,
  Predicted = predictions,
  Residuals = test_data$Y - predictions
)


plot2 <- ggplot(results, aes(x = Actual, y = Predicted)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  labs(title = "Random Forest", x = "Number of JE cases (actual)", 
       y = "Number of JE casesa (predicted)") +
  theme_minimal()


plot3 <- ggplot(results, aes(x = Predicted, y = Residuals)) +
  geom_point(color = "purple", alpha = 0.6) +
  geom_hline(yintercept = 0, color = "red") +
  geom_smooth(method = "loess", color = "blue", se = FALSE) +
  labs(title = "Residual analysis", x = "Number of JE casesa (predicted)", y = "residual") +
  theme_minimal()

