# AA - Case Study. Code written by Jeremy Tu - jtu5
# Kaggle: https://www.kaggle.com/competitions/favorita-grocery-sales-forecasting/overview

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
train = fst:::read_fst(paste0(path, 'train', '_clean.fst'), as.data.table = T)
setkey(train, item_nbr, date)

# Aggreaget to DAY-ITEM level
train = train[, .(unit_sales = sum(unit_sales, na.rm = T),
                  promo_num = sum(onpromotion, na.rm = T)), .(date, item_nbr)]

# Set Year, Month, Week, Day Features
train$year = year(train$date)
train$month = month(train$date)
train$weekno = week(train$date)
train$dotw = wday(train$date)
train$is_WEEKEND = ifelse(train$dotw %in% c(1, 7), 1, 0)

#Lag
train[, lag_7 := shift(unit_sales, n = 7, type = "lag"), by = item_nbr]

# reorder for readaibility
train = train[, .(date, year, month, weekno, dotw, lag_7, is_WEEKEND, item_nbr, unit_sales, promo_num)]

# Item
items = fst:::read_fst(paste0(path, 'items', '.fst'), as.data.table = T)
setkey(items, item_nbr)

train = left_join(train, items, by = "item_nbr")
train$is_GROCERY_I = ifelse(train$family == "GROCERY I", 1, 0)
train$is_BEVERAGES = ifelse(train$family == "BEVERAGES", 1, 0)
train$is_CLEANING = ifelse(train$family == "CLEANING", 1, 0)
train$is_PRODUCE = ifelse(train$family == "PRODUCE", 1, 0)

train$family = NULL
train$class = NULL

# Oil
oil = fst:::read_fst(paste0(path, 'oil', '_clean.fst'), as.data.table = T)
setkey(oil, date)
train = left_join(train, oil, by = "date")

# Holiday
holiday = fst:::read_fst(paste0(path, 'holidays', '_clean.fst'), as.data.table = T)
setkey(holiday, date)

holiday$is_HOLIDAY = ifelse(holiday$type == "Holiday", 1, 0)
holiday$is_EVENT = ifelse(holiday$type == "Event", 1, 0)
holiday$is_ADDITIONAL = ifelse(holiday$type == "Additional", 1, 0)
holiday$is_LOCAL = ifelse(holiday$locale == "Local", 1, 0)
holiday$is_NATIONAL = ifelse(holiday$locale == "National", 1, 0)
holiday$is_TERREMOTO = ifelse(holiday$description %like% "Terremoto Manabi", 1, 0)
holiday$date = as.Date(holiday$date)

holiday = aggregate(cbind(is_HOLIDAY, is_EVENT, is_ADDITIONAL, is_LOCAL, is_NATIONAL, is_TERREMOTO) ~ date, data = holiday, FUN = max)

train = left_join(train, holiday, by = "date")

train[is.na(is_HOLIDAY)]$is_HOLIDAY = 0
train[is.na(is_EVENT)]$is_EVENT = 0
train[is.na(is_ADDITIONAL)]$is_ADDITIONAL = 0
train[is.na(is_LOCAL)]$is_LOCAL = 0
train[is.na(is_NATIONAL)]$is_NATIONAL = 0
train[is.na(is_TERREMOTO)]$is_TERREMOTO = 0

# Roll means (lag by 1_)
train[, rollmean_3 := zoo:::rollmean(unit_sales, k = 3, fill = NA, align = "right"), by = item_nbr]
train$rollmean_3 = zoo:::na.locf(train$rollmean_3, na.rm = F) # Forward fill
train$rollmean_3 = zoo:::na.locf(train$rollmean_3, fromLast = T, na.rm = F) # Back fill

train[, rollmean_7 := zoo:::rollmean(unit_sales, k = 7, fill = NA, align = "right"), by = item_nbr]
train$rollmean_7 = zoo:::na.locf(train$rollmean_7, na.rm = F) # Forward fill
train$rollmean_7 = zoo:::na.locf(train$rollmean_7, fromLast = T, na.rm = F) # Back fill

train[, rollmean_15 := zoo:::rollmean(unit_sales, k = 15, fill = NA, align = "right"), by = item_nbr]
train$rollmean_15 = zoo:::na.locf(train$rollmean_15, na.rm = F) # Forward fill
train$rollmean_15 = zoo:::na.locf(train$rollmean_15, fromLast = T, na.rm = F) # Back fill

train[, rollmean_30 := zoo:::rollmean(unit_sales, k = 30, fill = NA, align = "right"), by = item_nbr]
train$rollmean_30 = zoo:::na.locf(train$rollmean_30, na.rm = F) # Forward fill
train$rollmean_30 = zoo:::na.locf(train$rollmean_30, fromLast = T, na.rm = F) # Back fill


# Change date
train = train[date >= "2014-08-15"]

# Split Train/Validate
train_data = train[date < max(date) - 28]
test_data = train[date >= max(date) - 28 & date < max(date) - 14]
validate_data = train[date >= max(date) - 14]

train_data = na.omit(train_data)

path = '/proj/analytics/store/jtu5/Work/Case Study/Data/ModelData/'
fst:::write_fst(train_data, paste0(path, 'train_data_1.fst'))
fst::write_fst(validate_data, paste0(path, 'validate_data_1.fst'))
fst:::write_fst(test_data, paste0(path, 'test_data_1.fst'))

# Linear Modeling
path = '/proj/analytics/store/jtu5/Work/Case Study/Data/ModelData/'
train_data = fst:::read_fst(paste0(path, 'train_data_1.fst'), as.data.table = T)
validate_data = fst:::read_fst(paste0(path, 'validate_data_1.fst'), as.data.table = T)
test_data = fst:::read_fst(paste0(path, 'test_data_1.fst'), as.data.table = T)

# Requires Tsibble
td_ts = as_tsibble(train_data, key = "item_nbr", index = "date")
test_ts = as_tsibble(test_data, key = "item_nbr", index = "date")
val_ts = as_tsibble(validate_data, key = "item_nbr", index = "date")

# Try 1 - All Features, box cox Lambda
start.time = Sys.time()
model = model(td_ts, tslm = TSLM(unit_sales ~ lag_7 + year + month + weekno + dotw + is_WEEKEND + 
                                   rollmean_7 + rollmean_15 + rollmean_30 + promo_num + perishable + 
                                   is_GROCERY_I + is_BEVERAGES + is_CLEANING + is_PRODUCE + 
                                   dcoilwtico + is_HOLIDAY + is_EVENT + is_ADDITIONAL + is_LOCAL + is_NATIONAL + is_TERREMOTO)) 
end.time.model = Sys.time()

start.time.forecast = Sys.time()
forecast = fabletools:::forecast(model, test_ts) %>% as.data.table() %>% setnames(".mean", "PRED")
end.time.forecast = Sys.time()
print(paste0("Time for model: ", as.numeric(difftime(end.time.model, start.time, units = "secs"))/60))
print(paste0("Time for forecast: ", start.time.forecast - end.time.forecast))

forecast$PRED[forecast$PRED < 0] = 0

saveRDS(model, paste0(path, "TSLM/model_1.rds"))
saveRDS(forecast, paste0(path, "TSLM/TSLM_1_forecast.rds"))

model = readRDS(paste0(path, "TSLM/model_1.rds"))
forecast = readRDS(paste0(path, "TSLM/TSLM_1_forecast.rds"))



forecast = left_join(forecast, test_data[, .(date, item_nbr, unit_sales)], by = c("date", "item_nbr"))
forecast_agg = forecast[, .(sales = sum(unit_sales.y, na.rm = T),
                            PRED = sum(PRED, na.rm = T)), .(date)]

rmse_ilvl = forecast %>% group_by(item_nbr) %>% summarise(rmse = MLmetrics:::RMSE(PRED, unit_sales.y)) %>% as.data.table()
rmse_ilvl$rmse = round(rmse_ilvl$rmse, 2)
  
rmse = round(mean(rmse_ilvl$rmse),2)
nwrmsle = round(NWRMSLE(forecast), 2)
quickgraph(forecast_agg, paste0("LM Model - Try 1 - RMSE: ", rmse, " - NWRMSLE: "), c('date', 'unit_sales', 'PRED'))

# Getting Insights
coef = coef(model)
coef = as.data.table(coef)

# Finding mean of each feature
coef_mean = aggregate(cbind(estimate, std.error, statistic, p.value) ~ term, data = coef, mean, na.rm = T)
coef_mean = mutate_if(coef_mean, is.numeric, round, 2)

# Item Analysis
# Add variation column
forecast$VARIANCE = forecast$PRED - forecast$unit_sales.y

item_var = forecast[, .(variance = sum(abs(VARIANCE), na.rm = T),
                        sales = sum(unit_sales.y, na.rm = T),
                        PRED = sum(PRED, na.rm = T)), .(item_nbr)]
# add rmse
item_var = left_join(item_var, rmse_ilvl, by = "item_nbr")
item_var = item_var[order(-rmse*sales)]

path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'
items = fst:::read_fst(paste0(path, 'items.fst'), as.data.table = T)
item_var = left_join(item_var, items, by = "item_nbr")
head(item_var, 10)

#item analysis
item = 2042947
item_dt = forecast[item_nbr == item, .(date, unit_sales.y, PRED)]
setnames(item_dt, "unit_sales.y", "sales")

title = paste0(item, " - ",  filter(item_var, item_nbr == item) %>% pull(family), " - Sales vs Pred - RMSE: ", filter(item_var, item_nbr == item) %>% pull(rmse))
quickgraph(item_dt, title, c("sales, PRED"))

item = 264299

# Good items
item_var[rmse < 10][order(-rmse*sales)] %>% View

item = 557256

item = 1239901

item = 1463693
item = 1464087
item = 1913257