
rm(list=ls());gc();cat('\014');
options(scipen = 999)
library(dygraphs)
library(fpp3)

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
  data[, logdiff := (log(data$PRED + 1) - log(data$unit_sales.y + 1))^2]
  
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

# train = fst:::read_fst(paste0(path, 'train', '_clean.fst'), as.data.table = T)
# setkey(train, item_nbr, date)
# 
# # Aggreaget to DAY-ITEM level
# train = train[, .(unit_sales = sum(unit_sales, na.rm = T),
#                   promo_num = sum(onpromotion, na.rm = T)), .(date, item_nbr)]
# 
# # Set Year, Month, Week, Day Features
# train$year = year(train$date)
# train$month = month(train$date)
# train$weekno = week(train$date)
# train$dotw = wday(train$date)
# train$is_WEEKEND = ifelse(train$dotw %in% c(1, 7), 1, 0)
# 
# #Lag
# train[, lag_7 := shift(unit_sales, n = 7, type = "lag"), by = item_nbr]
# train[, lag_1 := shift(unit_sales, n = 1, type = "lag"), by = item_nbr]
# train[, lag_15 := shift(unit_sales, n = 15, type = "lag"), by = item_nbr]
# train[, lag_30 := shift(unit_sales, n = 30, type = "lag"), by = item_nbr]
# train[, lag_3 := shift(unit_sales, n = 3, type = "lag"), by = item_nbr]
# 
# train[, rollmean_3 := zoo:::rollmean(lag_1, k = 3, fill = NA, align = "right"), by = item_nbr]
# train[, rollmean_3 := lapply(.SD, zoo:::na.locf, na.rm = F), by = item_nbr, .SDcols = "rollmean_3"] # Forward fill
# train[, rollmean_3 := lapply(.SD, zoo:::na.locf, fromLast = T, na.rm = F), by = item_nbr, .SDcols = "rollmean_3"] # Back fill
# 
# train[, rollmean_7 := zoo:::rollmean(lag_1, k = 7, fill = NA, align = "right"), by = item_nbr]
# train[, rollmean_7 := lapply(.SD, zoo:::na.locf, na.rm = F), by = item_nbr, .SDcols = "rollmean_7"] # Forward fill
# train[, rollmean_7 := lapply(.SD, zoo:::na.locf, fromLast = T, na.rm = F), by = item_nbr, .SDcols = "rollmean_7"] # Back fill
# 
# train[, rollmean_15 := zoo:::rollmean(lag_1, k = 15, fill = NA, align = "right"), by = item_nbr]
# train[, rollmean_15 := lapply(.SD, zoo:::na.locf, na.rm = F), by = item_nbr, .SDcols = "rollmean_15"] # Forward fill
# train[, rollmean_15 := lapply(.SD, zoo:::na.locf, fromLast = T, na.rm = F), by = item_nbr, .SDcols = "rollmean_15"] # Back fill
# 
# train[, rollmean_30 := zoo:::rollmean(lag_1, k = 30, fill = NA, align = "right"), by = item_nbr]
# train[, rollmean_30 := lapply(.SD, zoo:::na.locf, na.rm = F), by = item_nbr, .SDcols = "rollmean_30"] # Forward fill
# train[, rollmean_30 := lapply(.SD, zoo:::na.locf, fromLast = T, na.rm = F), by = item_nbr, .SDcols = "rollmean_30"] # Back fill
# 
# #Create NEW ITEM FLAG
# train[, NEW_ITEM := ifelse(.I == .I[1], 1, 0), by = item_nbr]
# 
# # Item
# items = fst:::read_fst(paste0(path, 'items', '.fst'), as.data.table = T)
# setkey(items, item_nbr)
# 
# train = left_join(train, items, by = "item_nbr")
# train$is_GROCERY_I = ifelse(train$family == "GROCERY I", 1, 0)
# train$is_BEVERAGES = ifelse(train$family == "BEVERAGES", 1, 0)
# train$is_CLEANING = ifelse(train$family == "CLEANING", 1, 0)
# train$is_PRODUCE = ifelse(train$family == "PRODUCE", 1, 0)
# 
# train$family = NULL
# train$class = NULL
# 
# # Oil
# oil = fst:::read_fst(paste0(path, 'oil', '_clean.fst'), as.data.table = T)
# setkey(oil, date)
# train = left_join(train, oil, by = "date")
# 
# # Holiday
# holiday = fst:::read_fst(paste0(path, 'holidays', '_clean.fst'), as.data.table = T)
# setkey(holiday, date)
# 
# holiday$is_HOLIDAY = ifelse(holiday$type == "Holiday", 1, 0)
# holiday$is_EVENT = ifelse(holiday$type == "Event", 1, 0)
# holiday$is_ADDITIONAL = ifelse(holiday$type == "Additional", 1, 0)
# holiday$is_LOCAL = ifelse(holiday$locale == "Local", 1, 0)
# holiday$is_NATIONAL = ifelse(holiday$locale == "National", 1, 0)
# holiday$is_TERREMOTO = ifelse(holiday$description %like% "Terremoto Manabi", 1, 0)
# holiday$date = as.Date(holiday$date)
# 
# holiday = aggregate(cbind(is_HOLIDAY, is_EVENT, is_ADDITIONAL, is_LOCAL, is_NATIONAL, is_TERREMOTO) ~ date, data = holiday, FUN = max)
# 
# train = left_join(train, holiday, by = "date")
# 
# train[is.na(is_HOLIDAY)]$is_HOLIDAY = 0
# train[is.na(is_EVENT)]$is_EVENT = 0
# train[is.na(is_ADDITIONAL)]$is_ADDITIONAL = 0
# train[is.na(is_LOCAL)]$is_LOCAL = 0
# train[is.na(is_NATIONAL)]$is_NATIONAL = 0
# train[is.na(is_TERREMOTO)]$is_TERREMOTO = 0
# 
# # Set to 0 NA from lag columns
# train[, c("lag_1", "lag_3","lag_7", "lag_15", "lag_30", "rollmean_3", "rollmean_7", "rollmean_15", "rollmean_30") := lapply(.SD, function(x) ifelse(is.na(x), 0, x)), .SDcols = c("lag_1", "lag_3", "lag_7", "lag_15", "lag_30", "rollmean_3", "rollmean_7", "rollmean_15", "rollmean_30")]
# 
# # Change date
# # train = train[date >= "2014-08-15"]
# 
# # Split Train/Validate
# train_data = train[date < max(date) - 28]
# test_data = train[date >= max(date) - 28 & date < max(date) - 14]
# validate_data = train[date >= max(date) - 14]
# 
# train_data = na.omit(train_data)
# 
# path = '/proj/analytics/store/jtu5/Work/Case Study/Data/ModelData/'
# fst:::write_fst(train_data, paste0(path, 'train_data_8.fst'))
# fst::write_fst(validate_data, paste0(path, 'validate_data_8.fst'))
# fst:::write_fst(test_data, paste0(path, 'test_data_8.fst'))

# Start Modeling Here:
train_data = fst:::read_fst(paste0(path, 'ModelData/train_data_7.fst'), as.data.table = T)
# validate_data = fst:::read_fst(paste0(path, 'ModelData/validate_data_7.fst'), as.data.table = T)
test_data = fst:::read_fst(paste0(path, 'ModelData/test_data_7.fst'), as.data.table = T)
# 
# train_data = fst:::read_fst(paste0(path, 'ModelData/train_data_8.fst'), as.data.table = T)
# test_data = fst:::read_fst(paste0(path, 'ModelData/test_data_8.fst'), as.data.table = T)

# Requires Tsibble
td_ts = as_tsibble(train_data, key = "item_nbr", index = "date")
test_ts = as_tsibble(test_data, key = "item_nbr", index = "date")

# Filter out unwanted rows relating to Item as we are doing model per item
td_ts = td_ts %>% select(-c(is_GROCERY_I, is_BEVERAGES, is_CLEANING, is_PRODUCE))

start.time = Sys.time()
model = model(td_ts, tslm = TSLM(log(unit_sales + 1) ~ year + month + weekno + dotw + is_WEEKEND + 
                                   rollmean_7 + rollmean_15 + rollmean_30 + 
                                   lag_1 + lag_15 + lag_30 + lag_7 + lag_3 +
                                   promo_num + perishable + 
                                   dcoilwtico +
                                   is_HOLIDAY + is_EVENT + is_ADDITIONAL + is_LOCAL + is_NATIONAL + is_TERREMOTO)) 
end.time.model = Sys.time()

saveRDS(model, paste0(path, "ModelData/TSLM/model_7.rds"))

recur_test_dt = test_ts %>% select(-c(unit_sales, is_GROCERY_I, is_BEVERAGES, is_CLEANING, is_PRODUCE))
recur_test_dt$PRED = 0

# Set NA to 0
recur_test_dt = recur_test_dt %>%
  mutate(
    lag_7 = replace_na(lag_7, 0),
    lag_1 = replace_na(lag_1, 0),
    lag_15 = replace_na(lag_15, 0),
    lag_30 = replace_na(lag_30, 0),
    lag_3 = replace_na(lag_3, 0),
    rollmean_30 = replace_na(rollmean_30, 0)
  )

date_list = unique(test_ts$date)
# Recursion
start.time.recur = Sys.time()
for(x in 1:14){
  forecast_input = recur_test_dt %>% filter(date %in% date_list[x])
  forecast = fabletools:::forecast(model, forecast_input) %>% as.data.table() %>% setnames(".mean", "ITEM_PRED")
  
  recur_test_dt = as.data.table(recur_test_dt)
  recur_test_dt[forecast, on = .(item_nbr, date), PRED := i.ITEM_PRED]
  
  recur_test_dt[, lag_1 := {if(.N >= x + 1){lag_1[x+1] = PRED[x]} 
    lag_1}, by = item_nbr]
  
  recur_test_dt[, rollmean_3 := {if(x < .N){rollmean_3[x+1] = (rollmean_3[x] * 3 - lag_3[x] + PRED[x]) / 3} 
    rollmean_3}, by = item_nbr]
  
  recur_test_dt[, rollmean_7 := {if(x < .N){rollmean_7[x+1] = (rollmean_7[x] * 3 - lag_7[x] + PRED[x]) / 3} 
    rollmean_7}, by = item_nbr] 
  
  recur_test_dt[, rollmean_15 := {if(x < .N){rollmean_15[x+1] = (rollmean_15[x] * 3 - lag_15[x] + PRED[x]) / 3} 
    rollmean_15}, by = item_nbr]
  
  recur_test_dt[, rollmean_30 := {if(x < .N){rollmean_3[x+1] = (rollmean_30[x] * 3 - lag_30[x] + PRED[x]) / 3} 
    rollmean_30}, by = item_nbr]
  
  recur_test_dt[, lag_3 := {if(.N >= x + 1){if(x >= 3){lag_3[x+1] = PRED[x - 2]}} 
    lag_3}, by = item_nbr]
  
  recur_test_dt[, lag_7 := {if(.N >= x + 1){if(x >= 7){lag_7[x+1] = PRED[x - 6]}} 
    lag_7}, by = item_nbr]
  
  recur_test_dt = as_tsibble(recur_test_dt, key = "item_nbr", index = "date")
  
}
end.time.recur = Sys.time()

print(paste0("Time for model: ", end.time.model - start.time))
print(paste0("Time for forecast: ", end.time.recur - start.time.recur))

saveRDS(recur_test_dt, paste0(path, "ModelData/TSLM/forecast_7.rds"))

# Looking at how well the forecast did
forecastdt = as.data.table(recur_test_dt)
forecastdt$PRED[forecastdt$PRED < 0] = 0
forecastdt = left_join(forecastdt, test_data[, .(date, item_nbr, unit_sales)], by = c("date", "item_nbr"))
agg = forecastdt[, .(sales = sum(unit_sales, na.rm = T),
                     (PRED = sum(PRED, na.rm = T))), .(date)]

fc_wo_big = forecastdt[!item_nbr == 2106464]
agg_2 = fc_wo_big[, .(sales = sum(unit_sales, na.rm = T),
                     (PRED = sum(PRED, na.rm = T))), .(date)]
# # Quick Test
start.time.forecast = Sys.time()
forecast = fabletools:::forecast(model, test_ts) %>% as.data.table() %>% setnames(".mean", "PRED")
end.time.forecast = Sys.time()
print(paste0("Time for model: ", as.numeric(difftime(end.time.model, start.time, units = "secs"))/60))
print(paste0("Time for forecast: ", start.time.forecast - end.time.forecast))
forecast$PRED[forecast$PRED < 0] = 0
forecast = left_join(forecast, test_data[, .(date, item_nbr, unit_sales)], by = c("date", "item_nbr"))
forecast_agg = forecast[, .(sales = sum(unit_sales.y, na.rm = T),
                            PRED = sum(PRED, na.rm = T)), .(date)]

rmse_ilvl = forecast %>% group_by(item_nbr) %>% summarise(rmse = MLmetrics:::RMSE(PRED, unit_sales.y)) %>% as.data.table()
rmse_ilvl$rmse = round(rmse_ilvl$rmse, 2)

rmse = round(mean(rmse_ilvl$rmse),2)

quickgraph(forecast_agg, paste0("LM Model - Try 1 - RMSE: ", rmse, " - NWRMSLE: "), c('date', 'unit_sales', 'PRED'))

# Forecast without data
# forecast = forecast(model, h = 10)
