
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

# Read in data and clean up
# Setkey is used for efficiency purposes just in case it is required
path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'

# 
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
# 
# # reorder for readaibility
# train = train[, .(date, year, month, weekno, dotw, lag_7, is_WEEKEND, item_nbr, unit_sales, promo_num)]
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
# # Roll means (lag by 1 day) We also need other Lag values to calculate rolling means
# train[, lag_1 := shift(unit_sales, n = 1, type = "lag"), by = item_nbr]
# train[, lag_3 := shift(unit_sales, n = 3, type = "lag"), by = item_nbr]
# train[, lag_15 := shift(unit_sales, n = 15, type = "lag"), by = item_nbr]
# train[, lag_30 := shift(unit_sales, n = 30, type = "lag"), by = item_nbr]
# 
# train[, rollmean_3 := zoo:::rollmean(lag_1, k = 3, fill = NA, align = "right"), by = item_nbr]
# train$rollmean_3 = zoo:::na.locf(train$rollmean_3, na.rm = F) # Forward fill
# train$rollmean_3 = zoo:::na.locf(train$rollmean_3, fromLast = T, na.rm = F) # Back fill
# 
# train[, rollmean_7 := zoo:::rollmean(lag_1, k = 7, fill = NA, align = "right"), by = item_nbr]
# train$rollmean_7 = zoo:::na.locf(train$rollmean_7, na.rm = F) # Forward fill
# train$rollmean_7 = zoo:::na.locf(train$rollmean_7, fromLast = T, na.rm = F) # Back fill
# 
# train[, rollmean_15 := zoo:::rollmean(lag_1, k = 15, fill = NA, align = "right"), by = item_nbr]
# train$rollmean_15 = zoo:::na.locf(train$rollmean_15, na.rm = F) # Forward fill
# train$rollmean_15 = zoo:::na.locf(train$rollmean_15, fromLast = T, na.rm = F) # Back fill
# 
# train[, rollmean_30 := zoo:::rollmean(lag_1, k = 30, fill = NA, align = "right"), by = item_nbr]
# train$rollmean_30 = zoo:::na.locf(train$rollmean_30, na.rm = F) # Forward fill
# train$rollmean_30 = zoo:::na.locf(train$rollmean_30, fromLast = T, na.rm = F) # Back fill
# 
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
# fst:::write_fst(train_data, paste0(path, 'train_data_4.fst'))
# fst::write_fst(validate_data, paste0(path, 'validate_data_4.fst'))
# fst:::write_fst(test_data, paste0(path, 'test_data_4.fst'))



train_data = fst::read_fst(paste0(path, "/ModelData/train_data_4.fst"), as.data.table = T)
test_data = fst::read_fst(paste0(path, "/ModelData/test_data_4.fst"), as.data.table = T)
 
# train_data = as.data.frame(train_data)
# test_data = as.data.frame(test_data)

item_list = split(train_data, test_data$item_nbr)
# rm(train_data)
test_list = split(test_data, test_data$item_nbr)

forecastdt = data.table()
coefdt = data.table()
model_list = list()

# Add Holidays
holiday = fst:::read_fst(paste0(path, 'holidays_clean.fst'), as.data.table = T)
setkey(holiday, date)

# Remove +1 or -1 for dates. These are included so we dont need windows either.
holiday$description = gsub("\\+\\d+|\\-\\d+", "", holiday$description)
holiday = as.data.frame(holiday[, .(date, description)])
setnames(holiday, "description", "holiday")
setnames(holiday, "date", "ds")

# Create function for forecasting
fc_prophet = function(item_list, test_list, y, holiday){
  
  # Setup parllel features
  num_cores = detectCores() - 1 #1 core for OS
  cl = makeCluster(num_cores)
  registerDoParallel(cl)
  
  start.time = Sys.time()
  results = foreach(x = seq_along(item_list), .packages = c('prophet', 'data.table')) %dopar% {
    
    #Item name
    item_name = as.character(names(item_list[x]))
    item_dt = item_list[[x]]
    setnames(item_dt, "date", "ds")
    setnames(item_dt, y, "y")
    
    #model
    model = prophet(holidays = holiday, yearly.seasonality = T, weekly.seasonality = T, daily.seasonality = F)
    
    # Add Features
    model = add_regressor(model, "promo_num", standardize = FALSE)
    model = add_regressor(model, "dcoilwtico", standardize = FALSE)
    model = add_regressor(model, "rollmean_3")
    model = add_regressor(model, "rollmean_7")
    model = add_regressor(model, "rollmean_15")
    model = add_regressor(model, "rollmean_30")
    model = add_regressor(model, "lag_3")
    model = add_regressor(model, "lag_7")
    model = add_regressor(model, "lag_15")
    model = add_regressor(model, "lag_30")
    model = add_regressor(model, "is_HOLIDAY")
    model = add_regressor(model, "is_EVENT")
    model = add_regressor(model, "is_ADDITIONAL")
    model = add_regressor(model, "is_LOCAL")
    model = add_regressor(model, "is_NATIONAL")
    model = add_regressor(model, "is_TERREMOTO")
    model = add_regressor(model, "year")
    model = add_regressor(model, "month")
    model = add_regressor(model, "weekno")
    model = add_regressor(model, "dotw")
    
    # Add Monthly Seasonality
    model = add_seasonality(model, name = "monthly", period = 30.5, fourier.order = 3)
    
    # Fit model
    model = fit.prophet(model, item_dt)
    
    test_dt = test_list[[x]] %>% rename(ds = date)
    forecastdt = data.table()
    
    test = predict(model, test_dt)
    test[, .(ds, yhat)]
    # Recurisve Forecasting
    for (i in 1:15){
      forecast = prophet:::predict.prophet(model, test_dt[i]) %>% as.data.table()
      forecastdt = rbind(forecastdt, forecast[, .(ds, yhat)])
      forecastdt$item_nbr[i] = item_name
      
      # Append all our new data to test_dt
      test_dt$unit_sales[i] = forecastdt$yhat[i]
      test_dt$lag_1[i+1] = test_dt$lag_1[i]
      
    }
    
    coef = prophet:::regressor_coefficients(model)
    coefdt = as.data.table(coef)
    coefdt$item_nbr = item_name
    
    return(list(model = model, forecastdt = forecastdt, coefdt = coefdt))
  }
  stopCluster(cl)
  end.time = Sys.time()
  
  print(paste0("Time for Model & Forecast: ", end.time - start.time))
  
  return(results)
}

# Create function fore forecast analysis
fc_analysis = function(testdt, y, title, item = NULL){
  
  path = '/proj/analytics/store/jtu5/Work/Case Study/Data/ModelData/'
  dt = readRDS(paste0(path, "Prophet/RollMeanetc/", y, "_forecast.rds"))
  
  setnames(dt, "ds", "date")
  setnames(dt, "yhat", "PRED")
  
  # Set -ve foreacast to 0
  dt$PRED = ifelse(dt$PRED < 0, 0, dt$PRED)
  
  dt = left_join(dt, testdt[, .(date, item_nbr = as.character(item_nbr), y = get(y))], by = c("date", "item_nbr"))
  setnames(dt, "y", y)
  
  dt = dt[, .(date, item_nbr, PRED, y = get(y))]
  setnames(dt, "y", y)
  
  dtagg = dt[, .(y = sum(get(y), na.rm = T),
                 PRED = sum(PRED, na.rm = T)), .(date)]
  setnames(dtagg, "y", y)
  
  
  rmse_ilvl = dt %>% group_by(item_nbr) %>% summarise(rmse = MLmetrics:::RMSE(PRED, get(y))) %>% as.data.table()
  rmse_ilvl$rmse = round(rmse_ilvl$rmse, 2)
  rmse = round(mean(rmse_ilvl$rmse),2)
  
  #Need to fix perishables for nwrsmle
  nwrsmle_perish = dt[, .(date, item_nbr, y = get(y), PRED)]
  setnames(nwrsmle_perish, "y", y)
  
  path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'
  items = fst:::read_fst(paste0(path, 'items', '.fst'), as.data.table = T)
  setkey(items, item_nbr)
  
  nwrsmle_perish = left_join(nwrsmle_perish, items[, .(item_nbr = as.character(item_nbr), perishable)], by = "item_nbr")
  
  nwrmsle = round(NWRMSLE(nwrsmle_perish, y), 2)
  
  if(!is.null(item)){
    item_dt = dt[item_nbr == item, .(date, y = get(y), PRED)]
    setnames(item_dt, "y", y)
    rmse_ilvl = left_join(rmse_ilvl, items[, .(item_nbr = as.character(item_nbr), family)], by = "item_nbr")
    title = paste0(item, " - ",  filter(rmse_ilvl, item_nbr == item) %>% pull(family), " - Sales vs Pred - RMSE: ", filter(rmse_ilvl, item_nbr == item) %>% pull(rmse))
    quickgraph(item_dt, title, c('date', y, 'PRED'))
  }else{
    quickgraph(dtagg, title = paste0(y, " - RMSE: ", rmse, " | NWRSMLE: ", nwrmsle), c('date', y, 'PRED'))
  }

}

#Saving
fc_save = function(result, y){
  for (result in results){
    model_list[[result$forecastdt$item_nbr[1]]] = result$model
    forecastdt = rbind(forecastdt, as.data.table(result$forecastdt), fill = T)
    coefdt = rbind(coefdt, as.data.table(result$coefdt), fill = T)
  }
  
  path = '/proj/analytics/store/jtu5/Work/Case Study/Data/ModelData/'
  saveRDS(model_list, paste0(path, "Prophet/RollMeanetc/", y, "_model.rds"))
  saveRDS(forecastdt, paste0(path, "Prophet/RollMeanetc/", y, "_forecast.rds"))
  saveRDS(coefdt, paste0(path, "Prophet/RollMeanetc/", y, "_coef.rds"))
  rm(model_list)
  rm(results)
}

# Main
# unit_sales
y = "unit_sales"
results = fc_prophet(item_list, test_list, y, holiday)
fc_save(results, y)

fc_analysis(test_data, y, "Rollmean 7")
item = 2042947
fc_analysis(test_data, y, "Rollmean_7", item)
