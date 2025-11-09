rm(list=ls())
gc()
library(tidyverse)
library(openxlsx)
library(jsonlite)
library(stats)
library(tseries)
library(astsa)
library(forecast)
library(forecastHybrid)
library(prophet)
library(caret)
library(bsts)
library(patchwork)
library(Cairo)
library(ggpubr)
library(paletteer)
setwd("../data/")
library(dplyr)
library(ggplot2)
library(openxlsx)
library(data.table)
library(forecast)
library(tseries)
source("./theme_set.R")
source("./ggplot.R")

datafile_single <- fread("2004-2024_Henan_Month_incidence.txt",
                         sep = "\t",header = T)

datafile_single$date <- as.Date(
     paste(datafile_single$year, datafile_single$month, "01", sep = "-"),
     format = "%Y-%m-%d"
)

head(datafile_single)

ts_obse <- ts(
     datafile_single$value,
     start = c(2004, 1),  
     end = c(2024, 12),    
     frequency = 12        
)
ts_obse

add_value <- 0.1
train_length <- 12 * 14
test_length <- 12 * 7
forcast_length <- 12 * 4
ts_train <- head(ts_obse, train_length) + add_value
ts_test <- tail(ts_obse, test_length)
# NNET --------------------------------------------------------------------

mod <- nnetar(ts_train, lambda = "auto")
outcome <- forecast(mod, h = test_length)

outcome_plot_1 <- data.frame(
     date = zoo::as.Date(time(outcome$x)),
     simu = as.numeric(as.matrix(outcome$x)) - add_value,
     fit = as.numeric(as.matrix(outcome$fitted)) - add_value
)
outcome_plot_2 <- data.frame(
     date = zoo::as.Date(time(outcome$mean)),
     mean = as.matrix(outcome$mean) - add_value
)

fit_goodness <- data.frame(
     Method = "Neural Network",
     Index = index_labels,
     Train = evaluate_forecast(
          outcome_plot_1$fit[!is.na(outcome_plot_1$fit)],
          outcome_plot_1$simu[!is.na(outcome_plot_1$fit)]
     ),
     Test = evaluate_forecast(outcome_plot_2$mean, ts_test),
     "Train and Test" = evaluate_forecast(c(
          outcome_plot_1$fit[-which(is.na(outcome_plot_1$fit))],
          outcome_plot_2$mean
     ), ts_obse[-which(is.na(outcome_plot_1$fit))])
)

fig_nnet_1 <- plot_outcome(
     outcome_plot_1,
     outcome_plot_2,
     datafile_single,
     # split_date,
     # max_case,
     1,
     F,
     "Neural Network"
)

periods_df <- data.frame(
     start = c(min(datafile_single$date), split_dates),
     end = c(split_dates, max(datafile_single$date)),
     period = split_periods
)


fig_nnet_1 <- fig_nnet_1 +
     
     geom_rect(data = periods_df, 
               aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, 
                   fill = period), 
               alpha = 0.2,show.legend = FALSE) +
     
     scale_fill_manual(values = c("lightblue","lightpink", "lightgreen", "lightyellow", 
                                  "lightgray","#FFCCCB")) +
   
     geom_text(data = periods_df, 
               aes(x = start + (end - start)/2, y = 200, label = period),
               vjust = 0, size = 3, angle = 90) +
 
     theme(legend.position = "bottom")
rm(mod, outcome, outcome_plot_1, outcome_plot_2)
# Prophet -------------------------------------------------------------------

mod <- prophet(
     data.frame(
          ds = zoo::as.Date(time(ts_train)),
          y = as.numeric(ts_train)
     ),
     interval.width = 0.95,
     weekly.seasonality = FALSE,
     daily.seasonality = FALSE
)
future <- make_future_dataframe(mod, periods = test_length, freq = "month")
outcome <- predict(mod, future)

outcome_plot_1 <- data.frame(
     date = as.Date(mod$history.dates),
     simu = as.numeric(ts_train) - add_value,
     fit = as.numeric(outcome$yhat[1:length(ts_train)]) - add_value
)
outcome_plot_2 <- data.frame(
     date = as.Date(outcome$ds),
     mean = as.numeric(outcome$yhat) - add_value,
     lower_80 = as.numeric(outcome$yhat_lower) - add_value,
     lower_95 = as.numeric(outcome$yhat_lower) - add_value,
     upper_80 = as.numeric(outcome$yhat_upper) - add_value,
     upper_95 = as.numeric(outcome$yhat_upper) - add_value
) |>
     tail(test_length)

fit_goodness <- fit_goodness |>
     rbind(
          data.frame(
               Method = "Prophet",
               Index = index_labels,
               Train = evaluate_forecast(outcome_plot_1$simu, outcome_plot_1$fit),
               Test = evaluate_forecast(outcome_plot_2$mean, ts_test),
               "Train and Test" = evaluate_forecast(c(outcome_plot_1$fit, outcome_plot_2$mean), ts_obse)
          )
     )

fig_prophet_1 <- plot_outcome(
     outcome_plot_1,
     outcome_plot_2,
     datafile_single,
     # split_date,
     # max_case,
     2,
     T,
     "Prophet"
)

periods_df <- data.frame(
     start = c(min(datafile_single$date), split_dates),
     end = c(split_dates, max(datafile_single$date)),
     period = split_periods
)


fig_prophet_1 <- fig_prophet_1 +
     
     geom_rect(data = periods_df, 
               aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, 
                   fill = period), 
               alpha = 0.2,show.legend = FALSE) +
     
     scale_fill_manual(values = c("lightblue","lightpink", "lightgreen", "lightyellow", 
                                  "lightgray","#FFCCCB")) +
   
     geom_text(data = periods_df, 
               aes(x = start + (end - start)/2, y = 200, label = period),
               vjust = 1, size = 3, angle = 90) +
    
     theme(legend.position = "bottom")
rm(mod, future, outcome, outcome_plot_1, outcome_plot_2)

# ETS ---------------------------------------------------------------------

mod <- ets(ts_train, ic = "aicc", lambda = "auto")
outcome <- forecast(mod, h = test_length)

outcome_plot_1 <- data.frame(
     date = zoo::as.Date(time(outcome$x)),
     simu = as.numeric(as.matrix(outcome$x)) - add_value,
     fit = as.numeric(as.matrix(outcome$fitted)) - add_value
)
outcome_plot_2 <- data.frame(
     date = zoo::as.Date(time(outcome$mean)),
     mean = as.matrix(outcome$mean) - add_value,
     lower_80 = as.matrix(outcome$lower[, 1]) - add_value,
     lower_95 = as.matrix(outcome$lower[, 2]) - add_value,
     upper_80 = as.matrix(outcome$upper[, 1]) - add_value,
     upper_95 = as.matrix(outcome$upper[, 2]) - add_value
)

fit_goodness <- fit_goodness |>
     rbind(
          data.frame(
               Method = "ETS",
               Index = index_labels,
               Train = evaluate_forecast(outcome_plot_1$simu, outcome_plot_1$fit),
               Test = evaluate_forecast(outcome_plot_2$mean, ts_test),
               "Train and Test" = evaluate_forecast(c(outcome_plot_1$fit, outcome_plot_2$mean), ts_obse)
          )
     )

fig_ets_1 <- plot_outcome(
     outcome_plot_1,
     outcome_plot_2,
     datafile_single,
     # split_date,
     # max_case,
     3,
     T,
     "ETS"
)

periods_df <- data.frame(
     start = c(min(datafile_single$date), split_dates),
     end = c(split_dates, max(datafile_single$date)),
     period = split_periods
)


fig_ets_1 <- fig_ets_1 +
  
     geom_rect(data = periods_df, 
               aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, 
                   fill = period), 
               alpha = 0.2,show.legend = FALSE) +
   
     scale_fill_manual(values = c("lightblue","lightpink", "lightgreen", "lightyellow", 
                                  "lightgray","#FFCCCB")) +
  
     geom_text(data = periods_df, 
               aes(x = start + (end - start)/2, y = 200, label = period),
               vjust = 1, size = 3, angle = 90) +

     theme(legend.position = "bottom")
rm(mod, outcome, outcome_plot_1, outcome_plot_2)

# SARIMA -------------------------------------------------------------------

mod <- auto.arima(ts_train, seasonal = T, ic = "aicc", lambda = "auto")
outcome <- forecast(mod, h = test_length)

outcome_plot_1 <- data.frame(
     date = zoo::as.Date(time(outcome$x)),
     simu = as.numeric(as.matrix(outcome$x)) - add_value,
     fit = as.numeric(as.matrix(outcome$fitted)) - add_value
)
outcome_plot_2 <- data.frame(
     date = zoo::as.Date(time(outcome$mean)),
     mean = as.matrix(outcome$mean) - add_value,
     lower_80 = as.matrix(outcome$lower[, 1]) - add_value,
     lower_95 = as.matrix(outcome$lower[, 2]) - add_value,
     upper_80 = as.matrix(outcome$upper[, 1]) - add_value,
     upper_95 = as.matrix(outcome$upper[, 2]) - add_value
)

fit_goodness <- fit_goodness |>
     rbind(
          data.frame(
               Method = "SARIMA",
               Index = index_labels,
               Train = evaluate_forecast(outcome_plot_1$fit, outcome_plot_1$simu),
               Test = evaluate_forecast(outcome_plot_2$mean, ts_test),
               "Train and Test" = evaluate_forecast(c(outcome_plot_1$fit, outcome_plot_2$mean), ts_obse)
          )
     )

fig_sarima_1 <- plot_outcome(
     outcome_plot_1,
     outcome_plot_2,
     datafile_single,
     # split_date,
     # max_case,
     4,
     T,
     "SARIMA"
)

periods_df <- data.frame(
     start = c(min(datafile_single$date), split_dates),
     end = c(split_dates, max(datafile_single$date)),
     period = split_periods
)


fig_sarima_1 <- fig_sarima_1 +
     
     geom_rect(data = periods_df, 
               aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, 
                   fill = period), 
               alpha = 0.2,show.legend = FALSE) +
     
     scale_fill_manual(values = c("lightblue","lightpink", "lightgreen", "lightyellow", 
                                  "lightgray","#FFCCCB")) +
  
     geom_text(data = periods_df, 
               aes(x = start + (end - start)/2, y = 200, label = period),
               vjust = 1, size = 3, angle = 90) +
  
     theme(legend.position = "bottom")
rm(mod, outcome, outcome_plot_1, outcome_plot_2)
# Mixture ts --------------------------------------------------------------

mod <- hybridModel(ts_train,
                   lambda = "auto",
                   models = c("aesn"),
                   a.args = list(seasonal = T),
                   weights = "equal", parallel = TRUE, num.cores = 10,
                   errorMethod = "MAE"
)
outcome <- forecast(mod, h = test_length)

outcome_plot_1 <- data.frame(
     date = zoo::as.Date(time(outcome$x)),
     simu = as.numeric(as.matrix(outcome$x)) - add_value,
     fit = as.numeric(as.matrix(outcome$fitted)) - add_value
)
outcome_plot_2 <- data.frame(
     date = zoo::as.Date(time(outcome$mean)),
     mean = as.matrix(outcome$mean) - add_value,
     lower_80 = as.matrix(outcome$lower[, 1]) - add_value,
     lower_95 = as.matrix(outcome$lower[, 2]) - add_value,
     upper_80 = as.matrix(outcome$upper[, 1]) - add_value,
     upper_95 = as.matrix(outcome$upper[, 2]) - add_value
)

fit_goodness <- fit_goodness |>
     rbind(
          data.frame(
               Method = "Hybrid",
               Index = index_labels,
               Train = evaluate_forecast(
                    outcome_plot_1$simu[!is.na(outcome_plot_1$fit)],
                    outcome_plot_1$fit[!is.na(outcome_plot_1$fit)]
               ),
               Test = evaluate_forecast(outcome_plot_2$mean, ts_test),
               "Train and Test" = evaluate_forecast(c(
                    outcome_plot_1$fit[-which(is.na(outcome_plot_1$fit))],
                    outcome_plot_2$mean
               ), ts_obse[-which(is.na(outcome_plot_1$fit))])
          )
     )

fig_hyb_1 <- plot_outcome(
     outcome_plot_1,
     outcome_plot_2,
     datafile_single,
     # split_date,
     # max_case,
     5,
     T,
     "Hybrid"
)

periods_df <- data.frame(
     start = c(min(datafile_single$date), split_dates),
     end = c(split_dates, max(datafile_single$date)),
     period = split_periods
)


fig_hyb_1 <- fig_hyb_1 +
     
     geom_rect(data = periods_df, 
               aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, 
                   fill = period), 
               alpha = 0.2,show.legend = FALSE) +
    
     scale_fill_manual(values = c("lightblue","lightpink", "lightgreen", "lightyellow", 
                                  "lightgray","#FFCCCB")) +
     
     geom_text(data = periods_df, 
               aes(x = start + (end - start)/2, y = 200, label = period),
               vjust = 1, size = 3, angle = 90) +
    
     theme(legend.position = "bottom")
rm(mod, outcome, outcome_plot_1, outcome_plot_2)

# Bayesian --------------------------------------------------------------
ss <- AddLocalLinearTrend(list(), ts_train)
ss <- AddSeasonal(ss, ts_train, nseasons = 12)
mod <- bsts(ts_train, state.specification = ss, niter = 500, seed = 20231007)

burn <- SuggestBurn(0.1, mod)
outcome <- predict.bsts(mod, horizon = test_length, burn = burn, quantiles = c(0.025, 0.1, 0.9, 0.975))

outcome_plot_1 <- data.frame(
     date = zoo::as.Date(time(ts_train)),
     simu = as.numeric(ts_train) - add_value,
     fit = as.numeric(-colMeans(mod$one.step.prediction.errors[-(1:burn), ]) + ts_train) - add_value
)
outcome_plot_2 <- data.frame(
     date = as.Date(time(ts_test)),
     mean = outcome$mean - add_value,
     lower_80 = outcome$interval[2, ] - add_value,
     lower_95 = outcome$interval[1, ] - add_value,
     upper_80 = outcome$interval[3, ] - add_value,
     upper_95 = outcome$interval[4, ] - add_value
)

fit_goodness <- fit_goodness |>
     rbind(
          data.frame(
               Method = "Bayesian Structural",
               Index = index_labels,
               Train = evaluate_forecast(
                    outcome_plot_1$simu[!is.na(outcome_plot_1$fit)],
                    outcome_plot_1$fit[!is.na(outcome_plot_1$fit)]
               ),
               Test = evaluate_forecast(outcome_plot_2$mean, ts_test),
               "Train and Test" = evaluate_forecast(
                    c(outcome_plot_1$fit, outcome_plot_2$mean),
                    ts_obse
               )
          )
     )

fig_baye_1 <- plot_outcome(
     outcome_plot_1,
     outcome_plot_2,
     datafile_single,
     # split_date,
     # max_case,
     6,
     T,
     "Bayesian Structural"
)

periods_df <- data.frame(
     start = c(min(datafile_single$date), split_dates),
     end = c(split_dates, max(datafile_single$date)),
     period = split_periods
)


fig_baye_1 <- fig_baye_1 +
    
     geom_rect(data = periods_df, 
               aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, 
                   fill = period), 
               alpha = 0.2,show.legend = FALSE) +
    
     scale_fill_manual(values = c("lightblue","lightpink", "lightgreen", "lightyellow", 
                                  "lightgray","#FFCCCB")) +
     
     geom_text(data = periods_df, 
               aes(x = start + (end - start)/2, y = 200, label = period),
               vjust = 1, size = 3, angle = 90) +
     
     theme(legend.position = "bottom")
rm(mod, outcome, outcome_plot_1, outcome_plot_2)

# summary table ---------------------------------------------------------

datafile_table <- fit_goodness |>
     mutate(
          Method = factor(Method, levels = models, labels = models_label),
          Train = round(Train, 2),
          Test = round(Test, 2),
          All = round(Train.and.Test, 2)
     ) |>
     arrange(Method) |>
     select(Method, Train, Test, All, Index)
datafile_table[is.na(datafile_table)] <- ""

table_build <- function(datafile_table, i) {
     index <- index_labels[i]
     data <- datafile_table[datafile_table$Index == index, 1:4]
     ggtexttable(data,
                 rows = NULL,
                 cols = c("Method", "Train", "Test", "All"),
                 theme = ttheme("blank", base_size = 10, padding = unit(c(5, 5), "mm"))
     ) |>
          tab_add_hline(at.row = nrow(datafile_table) / 4 + 1, row.side = "bottom", linewidth = 2) |>
          tab_add_hline(at.row = 1:2, row.side = "top", linewidth = 2) |>
          tab_add_title(paste(LETTERS[i + 6], ":", index, " of Models"), face = "bold", size = 14) |>
          tab_add_footnote("*Hybrid: Combined SARIMA, ETS, STL\nand Neural Network model",
                           just = "left", hjust = 1, size = 10
          )
}
fig_table <- lapply(1:length(index_labels), table_build, datafile_table = datafile_table) |>
     wrap_plots(plot_list, nrow = 1)
# save --------------------------------------------------------------------

fig_ts <- fig_nnet_1 + fig_prophet_1 + fig_ets_1 + fig_sarima_1 + fig_hyb_1 + fig_baye_1 +
     plot_layout(ncol = 2, guides = "collect") &
     theme(
          legend.position = "bottom",
          plot.margin = margin(5, 15, 5, 5)
     )

fig <- cowplot::plot_grid(fig_ts, fig_table, ncol = 1, rel_heights = c(3, 1))
fig
