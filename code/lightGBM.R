
library(lightgbm)
library(caret)
library(ggplot2)
library(DALEX)

setwd("../data/")
JE <- read_excel("For_regression.xlsx", sheet = 1)
JE <- as.data.frame(JE)
JE <- na.omit(JE)

set.seed(123)
train_index <- createDataPartition(JE$Y, p = 0.7, list = FALSE)
train_data <- JE[train_index, ]
test_data <- JE[-train_index, ]

dtrain <- lgb.Dataset(
  data = as.matrix(train_data[, 2:5]),
  label = train_data$Y
)
dtest <- lgb.Dataset.create.valid(
  dataset = dtrain,
  data = as.matrix(test_data[, 2:5]),
  label = test_data$Y
)

params <- list(
  objective = "regression",
  metric = "rmse",
  boosting_type = "gbdt",
  learning_rate = 0.05,
  num_leaves = 31,
  min_data_in_leaf = 20,
  feature_fraction = 0.8
)


model_lgb <- lgb.train(
  params = params,
  data = dtrain,
  valids = list(test = dtest),
  nrounds = 500,
  early_stopping_rounds = 20,
  verbose = 1
)

predictions <- predict(model_lgb, as.matrix(test_data[, 2:5]))

metrics <- postResample(pred = predictions, obs = test_data$Y)
mae <- mean(abs(test_data$Y - predictions))
mape <- mean(abs((test_data$Y - predictions) / test_data$Y)) * 100

print(metrics)
cat("MAE:", mae, "\nMAPE:", mape, "%\n")

importance <- lgb.importance(model_lgb, percentage = TRUE)

top_n <- min(15, nrow(importance))
library(ggplot2)

importance_plot <- importance[1:top_n, ]
importance_plot$Feature <- factor(importance_plot$Feature, 
                                  levels = importance_plot$Feature[order(importance_plot$Gain)])


jpeg(filename = "LightGBM variable importance.jpeg",width = 4800,
     height = 2400,units = "px",bg="white",res=600)
ggplot(importance_plot, aes(x = Gain, y = Feature)) +
  geom_col(fill = "steelblue", width = 0.7) +
  labs(title = "LightGBM variable importance",
       x = "Importance score",
       y = "") +
  theme_minimal() +
  scale_x_continuous(expand = c(0, 0))  
dev.off()
