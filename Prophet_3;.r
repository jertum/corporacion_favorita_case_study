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

td_df = as.data.frame(train_data)
ts_df = as.data.frame(test_data)

item_list = split(td_df, ts_df$item_nbr)
test_list = split(ts_df, ts_df$item_nbr)
forecastdt = data.table()
coefdt = data.table()
model_list = list()

# Add Holidays
path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'
holiday = fst:::read_fst(paste0(path, 'holidays_clean.fst'), as.data.table = T)
setkey(holiday, date)

holiday_prophet = holiday[, .(date, description)]
# Remove +1 or -1 for dates. These are included so we dont need windows either.
holiday_prophet$description = gsub("\\+\\d+|\\-\\d+", "", holiday_prophet$description)
holiday_prophet = as.data.frame(holiday_prophet)
setnames(holiday_prophet, "description", "holiday")
setnames(holiday_prophet, "date", "ds")

# Setup parllel features
num_cores = detectCores() - 1 #1 core for OS
cl = makeCluster(num_cores)
registerDoParallel(cl)

# Loop through each item
start.time = Sys.time()

results = foreach(x = seq_along(item_list), .packages = c('prophet', 'data.table')) %dopar% {
  
  #Item name
  item_name = as.character(names(item_list[x]))
  item_dt = item_list[[x]] %>% rename(ds = date, y = unit_sales)
  
  #model
  model = prophet(yearly.seasonality = TRUE, weekly.seasonality = TRUE, holidays = holiday_prophet)
  
  # Add Features
  # model = add_regressor(model, 'year')
  # model = add_regressor(model, "month")
  # model = add_regressor(model, "weekno")
  # model = add_regressor(model, "dotw")
  # model = add_regressor(model, "is_WEEKEND")
  model = add_regressor(model, "rollmean_7")
  model = add_regressor(model, "rollmean_15")
  model = add_regressor(model, "rollmean_30")
  model = add_regressor(model, "promo_num")
  # model = add_regressor(model, "perishable")
  # model = add_regressor(model, "is_GROCERY_I")
  # model = add_regressor(model, "is_BEVERAGES")
  # model = add_regressor(model, "is_CLEANING")
  # model = add_regressor(model, "is_PRODUCE")
  model = add_regressor(model, "dcoilwtico")
  # model = add_regressor(model, "is_HOLIDAY")
  # model = add_regressor(model, "is_EVENT")
  # model = add_regressor(model, "is_ADDITIONAL")
  # model = add_regressor(model, "is_LOCAL")
  # model = add_regressor(model, "is_NATIONAL")
  # model = add_regressor(model, "is_TERREMOTO")
  # model = add_regressor(model, "lag_7")
  
  # Fit model
  model = fit.prophet(model, item_dt)
  
  test_dt = test_list[[x]] %>% rename(ds = date, y = unit_sales)
  forecast = predict(model, test_dt)
  forecastdt = as.data.table(forecast)
  forecastdt$item_nbr = item_name
  
  coef = prophet:::regressor_coefficients(model)
  coefdt = as.data.table(coef)
  coefdt$item_nbr = item_name
  
  return(list(model = model, forecastdt = forecastdt, coefdt = coefdt))
}
stopCluster(cl)
end.time = Sys.time()

print(paste0("Time for Model & Forecast: ", end.time - start.time))

for (result in results){
  model_list[[result$forecastdt$item_nbr[1]]] = result$model
  forecastdt = rbind(forecastdt, as.data.table(result$forecastdt), fill = T)
  coefdt = rbind(coefdt, as.data.table(result$coefdt), fill = T)
}

path = '/proj/analytics/store/jtu5/Work/Case Study/Data/ModelData/'
saveRDS(model_list, paste0(path, "Prophet/model_7.rds"))
saveRDS(forecastdt, paste0(path, "Prophet/forecast_7.rds"))
saveRDS(coefdt, paste0(path, "Prophet/coef_7.rds"))

rm(model_list)
rm(results)

forecast_output = readRDS(paste0(path, "Prophet/forecast_7.rds"))
# Analysis
# Add Unit Sales
setnames(forecast_output, "ds", "date")
setnames(forecast_output, "yhat", "PRED")

# Set -ve foreacast to 0
forecast_output$PRED = ifelse(forecast_output$PRED < 0, 0, forecast_output$PRED)


forecast_output = left_join(forecast_output, test_data[, .(date, item_nbr = as.character(item_nbr), unit_sales)], by = c("date", "item_nbr"))

forecast_agg = forecast_output[, .(sales = sum(unit_sales, na.rm = T),
                                   PRED = sum(PRED, na.rm = T)), .(date)]

rmse_ilvl = forecast_output %>% group_by(item_nbr) %>% summarise(rmse = MLmetrics:::RMSE(PRED, unit_sales)) %>% as.data.table()
rmse_ilvl$rmse = round(rmse_ilvl$rmse, 2)
rmse = round(mean(rmse_ilvl$rmse),2)

#Need to fix perishables for nwrsmle
nwrsmle_perish = forecast_output[, .(date, item_nbr, unit_sales, PRED)]
path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'
items = fst:::read_fst(paste0(path, 'items', '.fst'), as.data.table = T)
setkey(items, item_nbr)
nwrsmle_perish = left_join(nwrsmle_perish, items[, .(item_nbr = as.character(item_nbr), perishable)], by = "item_nbr")

nwrmsle = round(NWRMSLE(nwrsmle_perish), 2)

quickgraph(forecast_agg, paste0("LM Model - Try 5 - RMSE: ", rmse, " - NWRMSLE: ", nwrmsle), c('date', 'unit_sales', 'PRED'))

# Item analysis
rmse_ilvl = left_join(rmse_ilvl, items[, .(item_nbr = as.character(item_nbr), family)], by = "item_nbr")


item = 2042947
item = 264299
item_dt = forecast_output[item_nbr == item, .(date, unit_sales, PRED)]
title = paste0(item, " - ",  filter(rmse_ilvl, item_nbr == item) %>% pull(family), " - Sales vs Pred - RMSE: ", filter(rmse_ilvl, item_nbr == item) %>% pull(rmse))
quickgraph(item_dt, title, c("sales, PRED"))
item = 557256

item = 1239901

item = 1463693
item = 1464087
item = 1913257

# Let's look at the residuals/variance
forecast_agg$Var = forecast_agg$PRED - forecast_agg$sales
quickgraph(forecast_agg, paste0("LM Model - Try 1 - RMSE: ", rmse, " - NWRMSLE: ", nwrmsle), c('date', 'unit_sales', 'PRED', 'Var'))

# Looks at coefs
path = '/proj/analytics/store/jtu5/Work/Case Study/Data/ModelData/'
coefdt = readRDS(paste0(path, 'Prophet/coef_3.rds'))
coefdt = as.data.table(coefdt)
coefmean = coefdt[, .(centre = mean(center), coef_lower = mean(coef_lower), coef = mean(coef), coef_upper = mean(coef_upper)), by=regressor]

# Plot Trend and Seasonal Copmonents
for (itemnum in names(model_list)){
  #get model
  current_model = model_list[[itemnum]]$model
  
  
  
}
