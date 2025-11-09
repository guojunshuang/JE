library(caret)
library(ggplot2)
library(readxl)
setwd("../data/")
JE <- read_excel("For_regression.xlsx", sheet = 1)
JE <- as.data.frame(JE)
JE <- na.omit(JE)

set.seed(123)
train_index <- createDataPartition(JE$Y, p = 0.7, list = FALSE)
train_data <- JE[train_index, ]
test_data <- JE[-train_index, ]


preProc <- preProcess(train_data[, 2:5], method = c("center", "scale"))
x_train_scaled <- predict(preProc, train_data[, 2:5])
x_test_scaled <- predict(preProc, test_data[, 2:5])


ctrl <- trainControl(
  method = "cv",
  number = 10,
  verboseIter = TRUE,
  summaryFunction = defaultSummary
)


tuneGrid <- expand.grid(
  k = seq(3, 30, by = 2)  
)
library(caret)

set.seed(123)
knn_model <- train(
  x = x_train_scaled,
  y = train_data$Y,
  method = "knn",
  metric = "RMSE",
  trControl = ctrl,
  tuneGrid = tuneGrid,
  preProcess = NULL  
)


print(knn_model)
best_k <- knn_model$bestTune$k

var_imp <- varImp(knn_model, scale = FALSE)
jpeg(filename = "KNN variable importance.jpeg",width = 3600,
     height = 1800,units = "px",bg="white",res=600)
print(plot(var_imp, main = "KNN variable importance"))
dev.off()
# 5. 预测与评估
predictions <- predict(knn_model, newdata = x_test_scaled)
metrics <- postResample(pred = predictions, obs = test_data$Y)
print(metrics)


results <- data.frame(
  Actual = test_data$Y,
  Predicted = predictions,
  Residuals = test_data$Y - predictions
)
mae <- mean(abs(results$Residuals))
mape <- mean(abs(results$Residuals / results$Actual)) * 100
cat("MAE:", mae, "\nMAPE:", mape, "%\n")

