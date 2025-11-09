

library(e1071)   
library(caret)    
library(ggplot2) 
library(DALEX)   
library(readxl)  

setwd("../data/")
JE <- read_excel("For_regression.xlsx", sheet = 1)
JE <- as.data.frame(JE)
JE <- na.omit(JE)


set.seed(123)
train_index <- createDataPartition(JE$Y, p = 0.7, list = FALSE)
train_data <- JE[train_index, ]
test_data <- JE[-train_index, ]


preproc <- preProcess(train_data[, 2:5], method = c("center", "scale"))
x_train_scaled <- predict(preproc, train_data[, 2:5])
x_test_scaled <- predict(preproc, test_data[, 2:5])
y_train <- train_data$Y
y_test <- test_data$Y
set.seed(123)
model_svr <- svm(
  x = x_train_scaled,
  y = y_train,
  type = "eps-regression",  
  kernel = "radial",        
  cost = 1,                 
  epsilon = 0.1,            
  gamma = 1/ncol(x_train_scaled)  
)

predictions <- predict(model_svr, x_test_scaled)


metrics <- postResample(pred = predictions, obs = y_test)
mae <- mean(abs(y_test - predictions))
mape <- mean(abs((y_test - predictions) / y_test)) * 100

print(metrics)

tune_grid <- expand.grid(
  cost = 2^(-1:5),       
  epsilon = seq(0.1, 0.5, 0.1),  
  gamma = c(0.01, 0.1, 1) 
)

library(e1071)

set.seed(123)
svr_tune <- tune.svm(
  x = x_train_scaled,  
  y = y_train,        
  cost = 2^(-1:5),    
  epsilon = seq(0.1, 0.5, 0.1),  
  gamma = c(0.01, 0.1, 1),       
  tunecontrol = tune.control(cross = 5)  
)


model_svr_tuned <- svr_tune$best.model


explainer <- DALEX::explain(
  model = model_svr_tuned,
  data = x_train_scaled,
  y = y_train,
  predict_function = function(m, x) predict(m, x),
  label = "SVR"
)


vi <- model_parts(explainer)
jpeg(filename = "SVR variable importance.jpeg",width = 4800,
     height = 2400,units = "px",bg="white",res=600)
plot(vi) + labs(title = "")
dev.off()
