
library(xgboost)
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


dtrain <- xgb.DMatrix(
  data = as.matrix(train_data[, 2:5]),
  label = train_data$Y
)

dtest <- xgb.DMatrix(
  data = as.matrix(test_data[, 2:5]),
  label = test_data$Y
)
params <- list(
  objective = "reg:squarederror",  
  eta = 0.05,                      
  max_depth = 6,                   
  min_child_weight = 1,           
  subsample = 0.8,                 
  colsample_bytree = 0.8       
)

set.seed(123)
model_xgb <- xgb.train(
  params = params,
  data = dtrain,
  nrounds = 500,                   
  early_stopping_rounds = 20,      
  watchlist = list(train = dtrain, test = dtest),
  verbose = 1                      
)

predictions <- predict(model_xgb, as.matrix(test_data[, 2:5]))


metrics <- postResample(pred = predictions, obs = test_data$Y)
mae <- mean(abs(test_data$Y - predictions))
mape <- mean(abs((test_data$Y - predictions) / test_data$Y)) * 100

print(metrics)

importance <- xgb.importance(
  feature_names = colnames(train_data[, 2:5]),
  model = model_xgb
)


jpeg(filename = "Xgboost variable importance.jpeg",width = 4800,
     height = 2400,units = "px",bg="white",res=600)
ggplot(importance, aes(x = reorder(Feature, Gain), y = Gain)) +
  geom_col(fill = "steelblue", alpha = 0.8) +
  coord_flip() +
  labs(title = "Xgboost variable importance", 
       x = "", y = "Importance score") +
  theme_minimal()
dev.off()
