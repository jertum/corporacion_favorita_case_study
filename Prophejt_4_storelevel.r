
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

path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'
# train = fst:::read_fst(paste0(path, 'train', '_clean.fst'), as.data.table = T)
# setkey(train, item_nbr, date)
# 
# items = fst:::read_fst(paste0(path, "items.fst"), as.data.table = T)
# setkey(items, item_nbr)
# 
# train = left_join(train, items, by = "item_nbr")
# train = train[family == "GROCERY I"]
# 
# #Lag
# train[, lag_7 := shift(unit_sales, n = 7, type = "lag"), by = c("item_nbr", "store_nbr")]
# train[, lag_1 := shift(unit_sales, n = 1, type = "lag"), by = c("item_nbr", "store_nbr")]
# train[, lag_3 := shift(unit_sales, n = 3, type = "lag"), by = c("item_nbr", "store_nbr")]
# train[, lag_15 := shift(unit_sales, n = 15, type = "lag"), by = c("item_nbr", "store_nbr")]
# train[, lag_30 := shift(unit_sales, n = 30, type = "lag"), by = c("item_nbr", "store_nbr")]
# 
# # Roll means
# train[, rollmean_3 := zoo:::rollmean(lag_1, k = 3, fill = NA, align = "right"), by = c("item_nbr", "store_nbr")]
# train$rollmean_3 = zoo:::na.locf(train$rollmean_3, na.rm = F) # Forward fill
# train$rollmean_3 = zoo:::na.locf(train$rollmean_3, fromLast = T, na.rm = F) # Back fill
# 
# train[, rollmean_7 := zoo:::rollmean(lag_1, k = 7, fill = NA, align = "right"), by = c("item_nbr", "store_nbr")]
# train$rollmean_7 = zoo:::na.locf(train$rollmean_7, na.rm = F) # Forward fill
# train$rollmean_7 = zoo:::na.locf(train$rollmean_7, fromLast = T, na.rm = F) # Back fill
# 
# train[, rollmean_15 := zoo:::rollmean(lag_1, k = 15, fill = NA, align = "right"), by = c("item_nbr", "store_nbr")]
# train$rollmean_15 = zoo:::na.locf(train$rollmean_15, na.rm = F) # Forward fill
# train$rollmean_15 = zoo:::na.locf(train$rollmean_15, fromLast = T, na.rm = F) # Back fill
# 
# train[, rollmean_30 := zoo:::rollmean(lag_1, k = 30, fill = NA, align = "right"), by = c("item_nbr", "store_nbr")]
# train$rollmean_30 = zoo:::na.locf(train$rollmean_30, na.rm = F) # Forward fill
# train$rollmean_30 = zoo:::na.locf(train$rollmean_30, fromLast = T, na.rm = F) # Back fill
# 
# stores = fst:::read_fst(paste0(path, 'stores.fst'), as.data.table = T)
# setkey(stores, store_nbr)
# stores = stores %>% mutate(dummy = 1) %>% tidyr:::pivot_wider(names_from = city, values_fill = list(dummy = 0), names_prefix = "city_", values_from = dummy)
# stores = stores %>% mutate(dummy = 1) %>% tidyr:::pivot_wider(names_from = state, values_fill = list(dummy = 0), names_prefix = "state_", values_from = dummy)
# stores = stores %>% mutate(dummy = 1) %>% tidyr:::pivot_wider(names_from = type, values_fill = list(dummy = 0), names_prefix = "store_type_", values_from = dummy)
# 
# train = left_join(train, stores, by = "store_nbr")
# 
# oil = fst:::read_fst(paste0(path, 'oil_clean.fst'), as.data.table = T)
# setkey(oil, date)
# 
# train = left_join(train, oil, by = "date")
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
# 
# fst:::write_fst(train_data, paste0(path, 'ModelData/train_data_5.fst'))
# fst::write_fst(validate_data, paste0(path, 'ModelData/validate_data_5.fst'))
# fst:::write_fst(test_data, paste0(path, 'ModelData/test_data_5.fst'))

train_data = fst:::read_fst(paste0(path, 'ModelData/train_data_5.fst'), as.data.table = T)
# validate_data = fst:::read_fst(paste0(path, 'ModelData/validate_data_2.fst'), as.data.table = T)
test_data = fst:::read_fst(paste0(path, 'ModelData/test_data_5.fst'), as.data.table = T)
# 
# items = fst:::read_fst(paste0(path, "items.fst"), as.data.table = T)
# train_data = left_join(train_data, items, by = "item_nbr")
# train_data = train_data[family == "GROCERY I"]

# train_data = train_data[date >= "2014-08-15"]
# train_data = as.data.frame(train_data)
# test_data = as.data.frame(test_data)
colnames(train_data) = gsub(" ", "_", colnames(train_data))
colnames(test_data) = gsub(" ", "_", colnames(test_data))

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
# setnames(holiday, "locale_name", "city")
# setnames(holiday, 'type', 'holiday_type')
# 
# holiday = holiday %>% mutate(dummy = 1) %>% tidyr:::pivot_wider(names_from = holiday_type, values_fill = list(dummy = 0), names_prefix = "holiday_type_", values_from = dummy)
# holiday = holiday %>% mutate(dummy = 1) %>% tidyr:::pivot_wider(names_from = city, values_fill = list(dummy = 0), names_prefix = "city_", values_from = dummy)
# holiday = holiday %>% mutate(dummy = 1) %>% tidyr:::pivot_wider(names_from = locale, values_fill = list(dummy = 0), names_prefix = "locale_", values_from = dummy)



# Create function for forecasting
fc_prophet = function(item_list, test_list, y, holiday_prophet){
  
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
    model = prophet(yearly.seasonality = TRUE, weekly.seasonality = TRUE, holidays = holiday)
    
    # Add Features
    regressor_cols = colnames(train_data)[!(colnames(train_data) %in% c("date", "unit_sales", "family", "class"))]
    
    for(col in regressor_cols){
      model = add_regressor(model, col)
    }
    
    # Fit model
    model = fit.prophet(model, item_dt)
    
    test_dt = test_list[[x]] %>% rename(ds = date)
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
  
  return(results)
}

# Create function fore forecast analysis
fc_analysis = function(testdt, y, title){
  
  path = '/proj/analytics/store/jtu5/Work/Case Study/Data/ModelData/'
  dt = readRDS(paste0(path, "Prophet/RollMeanetc/", y, "_forecast.rds"))
  
  setnames(dt, "ds", "date")
  setnames(dt, "yhat", "PRED")
  
  # Set -ve foreacast to 0
  dt$PRED = ifelse(dt$PRED < 0, 0, dt$PRED)
  
  dt = left_join(dt, testdt[, .(date, item_nbr = as.character(item_nbr), y = get(y))], by = c("date", "item_nbr"))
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
  
  quickgraph(dtagg, title = paste0(y, " - RMSE: ", rmse, " | NWRSMLE: ", nwrmsle), c('date', y, 'PRED'))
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
results = fc_prophet(item_list, test_list, y, holiday_prophet)
fc_save(results, y)
fc_analysis(test_data, y, "Rollmean 3")


