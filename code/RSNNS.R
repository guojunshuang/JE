
library(RSNNS)    
library(caret)    
library(ggplot2)  
library(DALEX)   
library(iml)     
library(readxl)

setwd("../data/")
JE <- read_excel("For_regression.xlsx", sheet = 1)
JE <- as.data.frame(JE)
JE <- na.omit(JE)


set.seed(123)
train_index <- createDataPartition(JE$Y, p = 0.7, list = FALSE)
train_data <- JE[train_index, ]
test_data <- JE[-train_index, ]


normalize_data <- function(x) {
  (x - min(x)) / (max(x) - min(x))
}


x_train <- apply(train_data[, 2:5], 2, normalize_data)
x_test <- apply(test_data[, 2:5], 2, normalize_data)


y_train <- normalize_data(train_data$Y)
y_test <- normalize_data(test_data$Y)


set.seed(123)
model_rsnns <- mlp(
  x = x_train,
  y = y_train,
  size = c(8, 4),       
  maxit = 500,          
  learnFunc = "Rprop",  
  linOut = TRUE,        
  inputsTest = x_test,  
  targetsTest = y_test
)


predictions_norm <- predict(model_rsnns, x_test)
predictions <- predictions_norm * (max(train_data$Y) - min(train_data$Y)) + min(train_data$Y)
actual <- test_data$Y


metrics <- postResample(pred = predictions, obs = actual)
mae <- mean(abs(actual - predictions))
mape <- mean(abs((actual - predictions) / actual)) * 100

print(metrics)

explainer <- DALEX::explain(
  model = model_rsnns,
  data = as.data.frame(x_train),
  y = train_data$Y,
  predict_function = function(m, x) predict(m, as.matrix(x)),
  label = "RSNNS"
)


vi <- model_parts(explainer)
jpeg(filename = "RSNNS variable importance.jpeg",width = 4800,
     height = 2400,units = "px",bg="white",res=600)
plot(vi) +
  labs(title = "") +
  theme_minimal()
dev.off()


results <- data.frame(
  Actual = actual,
  Predicted = predictions,
  Residuals = actual - predictions
)
