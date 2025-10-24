
rm(list=ls());gc();cat('\014');

library(dygraphs)
library(fpp3)
library(forecast)
library(prophet)
library(foreach)
library(doParallel)
options(scipen = 999)

# Functions
quickgraph = function(data, title, columns, label = NULL){
  plt.title = title
  plt = dygraph(data[, by = c(columns)]
                , width = "100%"
                , height = 650
                , main = plt.title) %>%
    dyOptions(drawPoints = F, strokeWidth = 1, connectSeparatedPoints = T, colors = c('black', 'red', '#008080', 'darkgreen'))  %>%
    dyAxis("y", label = label)
  plt_obj=list(plt)
  htmltools::browsable(htmltools::tagList(plt)) %>% show()
}

quicksplit = function(data, columns){
  dt = data[, .(unit_sales = sum(unit_sales, na.rm = T)), by = c("date", columns)]
  return(dt)
}

NWRMSLE = function(data, x, y){
  # Add Weight to data
  data$weight = ifelse(data$perishable == 1, 1.25, 1)
  # first we need to calculate log differences
  data[, logdiff := (log(data[[x]] + 1) - log(data[[y]] + 1))^2]
  
  # Calculate weighted sum of squared log errors
  wi_logdiff = sum(data$weight * data$logdiff)
  
  # calcualte sum of the weights
  wi = sum(data$weight)
  
  NWRMSLE = sqrt(wi_logdiff/wi)
  return(NWRMSLE)
}

# Read in data and clean up
# Setkey is used for efficiency purposes just in case it is required
path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'

Proph_global = readRDS(paste0(path, "ModelData/TSLM/Prophet_Global_1.rds"))

# Find item proportion from historical data
historical_data = fst:::read_fst(paste0(path, 'ModelData/train_data_7.fst'), as.data.table = T) %>% as.data.table()
item_proportions = historical_data %>% group_by(item_nbr) %>% summarize(avg_sales = mean(unit_sales)) %>% mutate(proportion = avg_sales / sum(avg_sales)) %>% as.data.table()



# We will not use recursion
# Load in TSLM model and forecast
train_data_TSLM = fst:::read_fst(paste0(path, 'ModelData/train_data_7.fst'), as.data.table = T)
# validate_data = fst:::read_fst(paste0(path, 'ModelData/validate_data_7.fst'), as.data.table = T)
test_data_TSLM = fst:::read_fst(paste0(path, 'ModelData/test_data_7.fst'), as.data.table = T)
test_data_TSLM[, (names(test_data_TSLM)) := lapply(.SD, function(x) ifelse(is.na(x), 0, x))] #Change NA to 0

unit_sales = test_data_TSLM[, .(date, item_nbr, unit_sales)] #Store unit_sales

test_data_TSLM = as_tsibble(test_data_TSLM, key = item_nbr, index = date)
model_TSLM = readRDS(paste0(path, "ModelData/TSLM/model_1.rds"))
forecast_TSLM = fabletools:::forecast(model_TSLM, test_data_TSLM) %>% as.data.table() %>% setnames(".mean", "PRED")
saveRDS(forecast_TSLM, paste0(path, "ModelData/Finals/TSLM_test_forecast.rds"))


# Read in Data
Prophet_global = readRDS(paste0(path, "ModelData/TSLM/Prophet_Global_1.rds"))
Prophet_Proportion = readRDS(paste0(path, "ModelData/TSLM/Prophet_itemproption_forecast.rds"))
forecast_TSLM = readRDS(paste0(path, "ModelData/Finals/TSLM_test_forecast.rds"))

setnames(Prophet_global, "ds", "date")
setnames(Prophet_global, "yhat", "GLOBAL_PRED")
Prophet_global = Prophet_global[, .(date, GLOBAL_PRED)]
Prophet_Proportion$date = as.Date(Prophet_Proportion$date, origin = "1970-01-01")

# Change pred_prop to be absolute values
Prophet_Proportion$pred_prop[Prophet_Proportion$pred_prop < 0] = 0

Prophet_sales_per_item = merge(Prophet_Proportion, Prophet_global, by = "date", all.x = T)
Prophet_sales_per_item$PRED_SALES = Prophet_sales_per_item$pred_prop * Prophet_sales_per_item$GLOBAL_PRED

forecast_TSLM$date = as.Date(forecast_TSLM$date, origin = "1970-01-01")
forecast_TSLM$item_nbr = as.character(forecast_TSLM$item_nbr)
forecast_TSLM$PRED[forecast_TSLM$PRED < 0] = 0

Final_forecast = merge(forecast_TSLM[, .(date, item_nbr, PRED)], Prophet_sales_per_item, by.x = c("item_nbr", "date"), by.y = c("item_nbr", "date")) %>% select(-c("pred_prop", "GLOBAL_PRED"))
setnames(Final_forecast, "PRED", "PRED_TSLM")
setnames(Final_forecast, "PRED_SALES", "PRED_PROPHET")

unit_sales$date = as.Date(unit_sales$date, origin = "1970-01-01")
unit_sales$item_nbr = as.character(unit_sales$item_nbr)
Final_forecast = merge(Final_forecast, unit_sales, by = c("item_nbr", "date"))

# ROlling Weights to find best weight per day
window = 3
weights = seq(0, 1, by = 0.1)

best_weights = data.table()

for(item in unique(Final_forecast$item_nbr)){
  item_data = Final_forecast[item_nbr == item]
  
  daywise_results = list()
  
  for (w in weights){
    item_data[, combined := w * PRED_PROPHET + (1 - w) * PRED_TSLM]
    
    item_data[, abs_variance := abs(combined - unit_sales)]
    # item_data[, rolling_rmse := zoo:::rollapply(
    #   combined,
    #   width = window,
    #   FUN = function(x, idx) {MLmetrics:::RMSE(item_data$unit_sales[seq_along(x)], x)},
    #   by.column = F,
    #   align = "right",
    #   fill = NA
    # )]
    item_data[, weight := w]
    daywise_results[[paste0("Weight_", w)]] = copy(item_data[, .(date, weight, abs_variance)])
  }
  
  combined_results = rbindlist(daywise_results)
  best_weight_day = combined_results[!is.na(abs_variance), .SD[which.min(abs_variance)], by = date]
  best_weight_day[, item_nbr := item]
  
  best_weights = rbind(best_weights, best_weight_day, fill = T)
}

Final_forecast = merge(Final_forecast, best_weights, by = c("item_nbr", "date"))

Final_forecast$Optimal_combined = Final_forecast$PRED_PROPHET * Final_forecast$weight + Final_forecast$PRED_TSLM * (1- Final_forecast$weight)


# Calculate RMSE
items = fst:::read_fst(paste0(path, 'items', '.fst'), as.data.table = T)
setkey(items, item_nbr)

rmse_item = Final_forecast %>% group_by(item_nbr) %>% summarise(rmse = MLmetrics:::RMSE(Optimal_combined, unit_sales)) %>% as.data.table()
rmse_item$rmse = round(rmse_item$rmse, 2)
rmse_total = round(mean(rmse_item$rmse), 2)

# Calculate NWRSMLE
nwrmsle_input = Final_forecast[, .(date, item_nbr, unit_sales, Optimal_combined)]
nwrmsle_input = left_join(nwrmsle_input, items[, .(item_nbr = as.character(item_nbr), perishable)], by = "item_nbr")
nwrmsle = round(NWRMSLE(nwrmsle_input, "Optimal_combined", "unit_sales"), 2)

Final_forecast_agg = Final_forecast[, .(Sales = sum(unit_sales, na.rm = T),
                                        PRED_ADJ = sum(Optimal_combined, na.rm = T)), .(date)]

title = paste0("Sales vs PRED_ADJ: Best min Variance per day. RMSE = ", rmse_total, ", NWRMSLE = ", nwrmsle)
quickgraph(Final_forecast_agg,title, c("date", "Sales", "PRED_ADJ"))


item = 2042947
item = 264299
item = 557256
item = 1239901
item = 1463693
item = 1464087
item = 1913257
item_dt = Final_forecast[item_nbr == item, .(date, unit_sales, PRED_ADJ = Optimal_combined)]
title = paste0(item, " - Sales vs Pred - RMSE: ", filter(rmse_item, item_nbr == item) %>% pull(rmse))
quickgraph(item_dt, title, c("sales, PRED"))
