# AA - Case Study. Code written by Jeremy Tu - jtu5
# Kaggle: https://www.kaggle.com/competitions/favorita-grocery-sales-forecasting/overview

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

NWRMSLE = function(data){
  # Add Weight to data
  data$weight = ifelse(data$perishable == 1, 1.25, 1)
  # first we need to calculate log differences
  data[, logdiff := (log(data$PRED + 1) - log(data$unit_sales + 1))^2]
  
  # Calculate weighted sum of squared log errors
  wi_logdiff = sum(data$weight * data$logdiff)
  
  # calcualte sum of the weights
  wi = sum(data$weight)
  
  NWRMSLE = sqrt(wi_logdiff/wi)
  return(NWRMSLE)
}

path = '/proj/analytics/store/jtu5/Work/Case Study/Data/ModelData/'
train_data = fst:::read_fst(paste0(path, 'train_data_1.fst'), as.data.table = T)
validate_data = fst:::read_fst(paste0(path, 'validate_data_1.fst'), as.data.table = T)
test_data = fst:::read_fst(paste0(path, 'test_data_1.fst'), as.data.table = T)

train_data$log1p_s = log1p(train_data$unit_sales)

agg = train_data[, .(unit_sales = sum(unit_sales, na.rm = T),
                     log1p_s = sum(log1p_s, na.rm = T)), .(date)]
quickgraph(agg[, .(date, log1p_s)], "log1p vs Sales", c("date", "log1p_s"))

# Change dates
train_data = train_data[date >= "2015-06-01"]
td_ts = as_tsibble(train_data, key = "item_nbr", index = "date")

start.time = Sys.time()
model = model(td_ts, tslm = TSLM(log1p_s ~ lag_7 + year + month + weekno + dotw + is_WEEKEND + rollmean_3 + rollmean_7 + rollmean_15 + rollmean_30 + promo_num + perishable + is_GROCERY_I + is_BEVERAGES + is_CLEANING + is_PRODUCE + dcoilwtico + is_HOLIDAY + is_EVENT + is_ADDITIONAL + is_LOCAL + is_NATIONAL + is_TERREMOTO)) 
end.time.model = Sys.time()

start.time.forecast = Sys.time()
forecast = fabletools:::forecast(model, test_ts) %>% as.data.table() %>% setnames(".mean", "PRED")
end.time.forecast = Sys.time()
print(paste0("Time for model: ", as.numeric(difftime(end.time.model, start.time, units = "secs"))/60))
print(paste0("Time for forecast: ", -(start.time.forecast - end.time.forecast)))

# Reverse our log1ps
forecast$PRED[forecast$PRED < 0] = 0
forecast$PRED_ADJ = expm1(forecast$PRED)

fc_agg = forecast[, .(unit_sales = sum(unit_sales, na.rm = T),
                      PRED_ADJ = sum(PRED_ADJ, na.rm = T)), .(date)]
quickgraph(fc_agg, "test", c("date", "PRED_ADJ", "unit_sales"))
