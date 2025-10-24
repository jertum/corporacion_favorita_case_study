
rm(list=ls());gc();cat('\014');

library(dygraphs)
library(fpp3)
library(forecast)
library(prophet)
library(foreach)
library(doParallel)
library(furrr)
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

NWRMSLE = function(data, y){
  # Add Weight to data
  data$weight = ifelse(data$perishable == 1, 1.25, 1)
  # first we need to calculate log differences
  data[, logdiff := (log(data$PRED + 1) - log(data[[y]] + 1))^2]
  
  # Calculate weighted sum of squared log errors
  wi_logdiff = sum(data$weight * data$logdiff)
  
  # calcualte sum of the weights
  wi = sum(data$weight)
  
  NWRMSLE = sqrt(wi_logdiff/wi)
  return(NWRMSLE)
}

fit_and_forecast_item = function(item_data){
  model = prophet(holidays = holiday)
  model = fit.prophet(model, item_data)
  
  future_dates = make_future_dataframe(model, periods = 15)
  forecast = predict(model, future_dates)
  forecast$item_nbr = item_data$item_nbr[1]
  
  forecast = forecast %>% select(ds, yhat, item_nbr) %>% rename(date = ds, forecasted_proportion = yhat)
  
  return(forecast)
  
}

# Read in data and clean up
# Setkey is used for efficiency purposes just in case it is required
path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'


# train = fst:::read_fst(paste0(path, 'train', '_clean.fst'), as.data.table = T)
# setkey(train, store_nbr, item_nbr, date)
# 
# # Aggregate to Store Level
# train = train[, .(unit_sales = sum(unit_sales, na.rm = T),
#                   numpromo = sum(onpromotion, na.rm = T)), .(date)]
# 
# # Set Year, Month, Week, Day Features
# train$year = year(train$date)
# train$month = month(train$date)
# train$weekno = week(train$date)
# train$dotw = wday(train$date)
# train$is_WEEKEND = ifelse(train$dotw %in% c(1, 7), 1, 0)
# 
# #Lag
# train[, lag_7 := shift(unit_sales, n = 7, type = "lag")]
# train[, lag_1 := shift(unit_sales, n = 1, type = "lag")]
# train[, lag_15 := shift(unit_sales, n = 15, type = "lag")]
# train[, lag_30 := shift(unit_sales, n = 30, type = "lag")]
# train[, lag_3 := shift(unit_sales, n = 3, type = "lag")]
# 
# # Roll means
# train[, rollmean_3 := zoo:::rollmean(lag_1, k = 3, fill = NA, align = "right")]
# train$rollmean_3 = zoo:::na.locf(train$rollmean_3, na.rm = F) # Forward fill
# train$rollmean_3 = zoo:::na.locf(train$rollmean_3, fromLast = T, na.rm = F) # Back fill
# 
# train[, rollmean_7 := zoo:::rollmean(lag_1, k = 7, fill = NA, align = "right")]
# train$rollmean_7 = zoo:::na.locf(train$rollmean_7, na.rm = F) # Forward fill
# train$rollmean_7 = zoo:::na.locf(train$rollmean_7, fromLast = T, na.rm = F) # Back fill
# 
# train[, rollmean_15 := zoo:::rollmean(lag_1, k = 15, fill = NA, align = "right")]
# train$rollmean_15 = zoo:::na.locf(train$rollmean_15, na.rm = F) # Forward fill
# train$rollmean_15 = zoo:::na.locf(train$rollmean_15, fromLast = T, na.rm = F) # Back fill
# 
# train[, rollmean_30 := zoo:::rollmean(lag_1, k = 30, fill = NA, align = "right")]
# train$rollmean_30 = zoo:::na.locf(train$rollmean_30, na.rm = F) # Forward fill
# train$rollmean_30 = zoo:::na.locf(train$rollmean_30, fromLast = T, na.rm = F) # Back fill
# 
# # Oil
# oil = fst:::read_fst(paste0(path, 'oil', '_clean.fst'), as.data.table = T)
# setkey(oil, date)
# train = left_join(train, oil, by = "date")
# 
# # Change date
# train = train[date >= "2014-08-15"]
# 
# # Split Train/Validate
# train_data = train[date < max(date) - 28]
# test_data = train[date >= max(date) - 28 & date < max(date) - 14]
# validate_data = train[date >= max(date) - 14]
# 
# train_data = na.omit(train_data)
# 
# path = '/proj/analytics/store/jtu5/Work/Case Study/Data/ModelData/'
# fst:::write_fst(train_data, paste0(path, 'train_data_6.fst'))
# fst::write_fst(validate_data, paste0(path, 'validate_data_6.fst'))
# fst:::write_fst(test_data, paste0(path, 'test_data_6.fst'))


train_data = fst:::read_fst(paste0(path, 'ModelData/train_data_6.fst'), as.data.table = T)
validate_data = fst:::read_fst(paste0(path, 'ModelData/validate_data_6.fst'), as.data.table = T)
test_data = fst:::read_fst(paste0(path, 'ModelData/test_data_6.fst'), as.data.table = T)

# Add Holidays
holiday = fst:::read_fst(paste0(path, 'holidays_clean.fst'), as.data.table = T)
setkey(holiday, date)

# Remove +1 or -1 for dates. These are included so we dont need windows either.
holiday$description = gsub("\\+\\d+|\\-\\d+", "", holiday$description)
holiday = as.data.frame(holiday[, .(date, description)])
setnames(holiday, "description", "holiday")
setnames(holiday, "date", "ds")

#Remove problem holidays
# holiday = holiday[-c(303, 304, 305), ]

setnames(train_data, "date", "ds")
setnames(train_data, "unit_sales", "y")
setnames(test_data, "date", "ds")
setnames(test_data, "unit_sales", "y")
setnames(validate_data, "date", "ds")
setnames(validate_data, "unit_sales", "y")

# Prophet Global
model = prophet(holidays = holiday)

# Add Features
model = add_regressor(model, "numpromo", mode = "multiplicative")
# model = add_regressor(model, "is_WEEKEND")
# model = add_regressor(model, "lag_7")
model = add_regressor(model, "lag_15")
model = add_regressor(model, "lag_1")
model = add_regressor(model, "lag_30")
model = add_regressor(model, "rollmean_3")
# model = add_regressor(model, "rollmean_7")
# model = add_regressor(model, "rollmean_30")
model = add_regressor(model, "rollmean_15")
model = add_regressor(model, "dcoilwtico")
# model = add_regressor(model, "year")
model = add_regressor(model, "month")
# model = add_regressor(model, "weekno")
model = add_regressor(model, "dotw")
# model = add_regressor(model, "lag_3")


# Fit model
model = fit.prophet(model, train_data)

# Forecast
# recur_test_dt = test_data[, !'y', with = FALSE]
recur_test_dt = validate_data[, !'y', with = FALSE]
recur_test_dt$yhat = 0
# Test Data
for(x in 1:15){
  forecast = predict(model, recur_test_dt[x])[, .(ds, yhat)]
  recur_test_dt[x]$yhat = forecast$yhat
  if(x < 14){
  recur_test_dt[x+1]$lag_1 = forecast$yhat
  
  recur_test_dt[x+1]$rollmean_3 = (recur_test_dt[x]$rollmean_3*3 - recur_test_dt[x]$lag_3 + forecast$yhat)/3
  recur_test_dt[x+1]$rollmean_7 = (recur_test_dt[x]$rollmean_7*3 - recur_test_dt[x]$lag_7 + forecast$yhat)/3
  recur_test_dt[x+1]$rollmean_15 = (recur_test_dt[x]$rollmean_15*3 - recur_test_dt[x]$lag_15 + forecast$yhat)/3
  recur_test_dt[x+1]$rollmean_30 = (recur_test_dt[x]$rollmean_30*3 - recur_test_dt[x]$lag_30 + forecast$yhat)/3
  
  if(x >= 3){ #Lag 3
    recur_test_dt[x+1]$lag_3 = recur_test_dt[x-2]$yhat
  }
  
  if(x >= 7){ #Lag 7
    recur_test_dt[x+1]$lag_7 = recur_test_dt[x-6]$yhat
  }
  }
}

# Recursion Analysis
fc_all = left_join(recur_test_dt[, .(date = ds, PRED = yhat)], validate_data[, .(date = ds, SALES = y)], by = "date")

rmse = round(MLmetrics::RMSE(fc_all$PRED, fc_all$SALES), 2)

quickgraph(fc_all[, .(date, SALES, PRED)], paste0("Sales vs Pred Global. RMSE: ", rmse), c("date", "SALES", "PRED"))

# prophet_plot_components(model, forecast)

# View Regressors
# coef = regressor_coefficients(model)

# saveRDS(recur_test_dt, paste0(path, "ModelData/TSLM/Prophet_Global_1.rds"))
saveRDS(recur_test_dt, paste0(path, "ModelData/TSLM/Prophet_Global_VALIDATE_1.rds"))

# 
# 
# forecast = predict(model, test_data) %>% as.data.table()
# fc_test = as.data.table(forecast)
# 
# setnames(fc_test, "ds", "date")
# setnames(fc_test, "yhat", "PRED")
# 
# fc_all = left_join(fc_test[, .(date, PRED)], test_data[, .(date = ds, SALES = y)], by = "date")
# 
# rmse = round(MLmetrics::RMSE(fc_all$PRED, fc_all$SALES), 2)
# 
# quickgraph(fc_all[, .(date, SALES, PRED)], paste0("Sales vs Pred Global. RMSE: ", rmse), c("date", "SALES", "PRED"))
# 
# prophet_plot_components(model, forecast)
# 
# # View Regressors
# coef = regressor_coefficients(model)

# Forecast proportion
historical_data = fst:::read_fst(paste0(path, 'ModelData/train_data_7.fst'), as.data.table = T)
daily_sales = historical_data %>% group_by(date) %>% summarize(total_sales = sum(unit_sales))



# test_data = fst:::read_fst(paste0(path, 'ModelData/test_data_7.fst'), as.data.table = T)
# test_data = test_data[, .(date, item_nbr)]
# setnames(test_data, "date", "ds")
# test_data = as.data.frame(test_data)

validate_data = fst:::read_fst(paste0(path, 'ModelData/validate_data_7.fst'), as.data.table = T)
validate_data = validate_data[, .(date, item_nbr)]
setnames(validate_data, "date", "ds")
validate_data = as.data.frame(validate_data)


i_prop = historical_data %>% left_join(daily_sales, by = "date") %>% mutate(proportion = unit_sales/total_sales)
i_prop = i_prop[, .(date, item_nbr, proportion)]

setnames(i_prop, "date", "ds")
setnames(i_prop, "proportion", "y")
i_prop = as.data.frame(i_prop)

# item_list = split(i_prop, test_data$item_nbr)
# test_list = split(test_data, test_data$item_nbr)
item_list = split(i_prop, validate_data$item_nbr)
validate_list = split(validate_data, validate_data$item_nbr)
forecast = data.table()
# model_list = list()
model_list = readRDS(paste0(path, "ModelData/TSLM/Prophet_ItemProprtion_model.rds"))
unforecasted_models = list()
# Setup parllel features
num_cores = detectCores() - 1 #1 core for OS
cl = makeCluster(num_cores)
registerDoParallel(cl)


start.time = Sys.time()
results = foreach(x = seq_along(item_list), .packages = c('prophet', 'data.table')) %dopar% {

  #Item name
  item_name = as.character(names(item_list[x]))
  # item_dt = item_list[[x]]
  # 
  # #model
  # model = prophet(holidays = holiday)
  # 
  # # Fit model
  # model = fit.prophet(model, item_dt)
  if(item_name %in% names(model_list)){
    model = model_list[item_name]
    
    future_dates = validate_list[[x]]
    
    forecast = predict(model, future_dates) %>% as.data.table()
    forecast$item_nbr = item_name
    setnames(forecast, paste0("X", item_name, ".ds"), "date")
    setnames(forecast, paste0("X", item_name, ".yhat"), "pred_prop")
    forecast = forecast[, .(date, item_nbr, pred_prop)]
  }else{
    unforecasted_models = item_name
  }
  
  

  return(list(model = model, forecast = forecast, unforecasted = unforecasted_models))
}
stopCluster(cl)

end.time = Sys.time()

print(paste0("Time for Model & Forecast: ", end.time - start.time))

final_modellist = list()
final_fclist = list()

for (i in seq_along(results)){
  forecast_data = as.data.table(results[[i]]$forecast)
  model_list[[results[[i]]$forecast$item_nbr[1]]] = results[[i]]$model
  unforecasted_models = results[[i]]$unforecasted
  final_fclist[[i]] = forecast_data
}

forecast_combined = rbindlist(final_fclist, fill = T)

# saveRDS(model_list, paste0(path, "ModelData/TSLM/Prophet_ItemProprtion_model.rds"))
# saveRDS(forecast_combined, paste0(path, "ModelData/TSLM/Prophet_itemproption_forecast.rds"))
saveRDS(forecast_combined, paste0(path, "ModelData/TSLM/Prophet_itemproption_VALIDATE_forecast.rds"))

# plan(multisession)
# start.time = Sys.time()
# item_data_list = i_prop %>% group_by(item_nbr) %>% group_split()
# forecast_list = future_map(item_data_list, ~fit_and_forecast_item(.x))
# all_forecast = bind_rows(forecast_list)
# end.time = Sys.time()
# print(paste0("Time for Model & Forecast: ", end.time - start.time))
# saveRDS(all_forecast, paste0(path, "ModelData/TSLM/Prophet_itemproption_forecast.rds"))



