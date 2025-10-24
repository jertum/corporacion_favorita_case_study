# AA - Case Study. Code written by Jeremy Tu - jtu5
# Kaggle: https://www.kaggle.com/competitions/favorita-grocery-sales-forecasting/overview
rm(list=ls());gc();cat('\014');

# how to calculate NWRMSLE
NWRMSLE = function(data){
  # first we need to calculate log differences
  data[, logdiff := (log(data$PRED + 1)- log(data$unit_sales - 1))^2]
  
  # Calculate weighted sum of squared log errors
  wi_logdiff = sum(data$weight * data$logdiff)
  
  # calcualte sum of the weights
  wi = sum(data$weight)
  
  NWRMSLE = sqrt(wi_logdiff/wi)
  return(NWRMSLE)
}

# Read in data
path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'

train = fst:::read_fst(paste0(path, 'train', '_clean.fst'), as.data.table = T)
setkey(train, store_nbr, item_nbr, date)

# Modify our data to include features and clean up for training
# train = train[return_flag == 1, unit_sales := 0] # Set returns to 0
train = train[, .(unit_sales = sum(unit_sales, na.rm = T)), .(date, item_nbr, onpromotion)] # Aggregate to item/day level

# Let's add in our features (i.e Year, Month, DOTW, target variable)
train$year = year(train$date)
train$month = month(train$date)
train$weekno = week(train$date)
train$dotw = wday(train$date, label = T)

# let's add our target as it is a shift of data.
# Target is 15 days as per the prompt (test data)
train[, target := shift(unit_sales, n = -15, type = "lead"), by = item_nbr]

# Add lag
train[, lag_1 := shift(unit_sales, n = 1, type = "lag")]
train[, lag_7 := shift(unit_sales, n = 7, type = "lag")]

# Cut down our data to 2 years
train = train[date >= "2015-01-01" & date <= "2017-01-01"]

# add in other features
items = fst:::read_fst(paste0(path, 'items', '.fst'), as.data.table = T)
setkey(items, item_nbr)
items$item_nbr = as.factor(items$item_nbr)

train = left_join(train, items, by = "item_nbr")

# split to a train set and a validate set
train_data = train[date < max(date) - 14]
validate_data = train[date >= max(date) - 14]

# Fit to linear regression model
model = lm(target ~ year + month + weekno + dotw + lag_1 + lag_7 + class + family + perishable, data = train_data)

# Test model
validate_data[, PRED := predict(model, newdata = validate_data)]

validate_data_day = validate_data[, .(unit_sales = sum(unit_sales, na.rm = T),
                                      PRED = sum(PRED, na.rm = T)), .(date)]
rmse = round(MLmetrics:::RMSE(validate_data_day$PRED, validate_data_day$unit_sales),2)
rmse

# Plot this
{
custom_y_axis = "function(d) { return (d/1000000); }"
plt.title = paste0("PRED vs ACTUALS for ", min(validate_data_day$date), " to ", max(validate_data_day$date))
main_pt = dygraph(validate_data_day
                  , width = "100%"
                  , height = 650
                  , main = plt.title) %>%
  dyLegend(width = 400, show = "always") %>%
  dyOptions(colors = c('black', 'red')) %>%
  dyAxis("y", label = "Total Sales (Millions)", axisLabelFormatter = custom_y_axis)
plt_obj = list(main_pt)
htmltools::browsable(htmltools::tagList(plt_obj)) %>% show()
}

# Investigating NAs in train_data
{
item_test = train[item_nbr == 99197]
{
  plt.title = paste0("NA Analysis")
  main_pt = dygraph(item_test[, .(date, unit_sales)]
                    , width = "100%"
                    , height = 650
                    , main = plt.title) %>%
    dyLegend(width = 400, show = "always") %>%
    dyOptions(colors = c('black', 'red')) %>%
    dyAxis("y", valueRange = c(min(item_test$unit_sales), max(item_test$unit_sales)))
  plt_obj = list(main_pt)
  htmltools::browsable(htmltools::tagList(plt_obj)) %>% show()
}

# Lets get item level dataset
train_itemlvl = train[, .(unit_sales = sum(unit_sales, na.rm = T)), .(date, item_nbr, onpromotion)]

#convert to tsibble so we can fill gaps
train_itemts = as_tsibble(train_itemlvl, key = "item_nbr", index = "date")

# let's test for that item above
item_test = as.data.table(filter(train_itemts, item_nbr == 99197))
all_dates = seq.Date(min(train_itemlvl$date), max(train_itemlvl$date), by = "day")
item_test = complete(item_test, item_nbr, date = all_dates)
item_test = as.data.table(item_test)

# This looks good, let's do this for the whole table now.
train_itemts$item_nbr = as.factor(train_itemts$item_nbr)
train_itemts = complete(train_itemts, item_nbr, date = all_dates)
train_itemts$unit_sales[is.na(train_itemts$unit_sales)] = 0
train_itemts$onpromotion[is.na(train_itemts$onpromotion)] = 0

# let's Reset and do this at item store level and save
train = fst:::read_fst(paste0(path, 'train', '_clean.fst'), as.data.table = T)
setkey(train, store_nbr, item_nbr, date)

train = tsibble::as_tsibble(train, key = c("item_nbr", "store_nbr"), index = "date")
train$item_nbr = as.factor(train$item_nbr)
train = tidyr::complete(train, item_nbr, date = all_dates)
train$unit_sales[is.na(train$unit_sales)] = 0
train$onpromotion[is.na(train$onpromotion)] = 0
train$return_flag = NULL

train = as.data.table(train)
fst:::write_fst(train, paste0(path, "train_clean.fst"))

# now we test our dataset
}

# Let's add in our store information into our train set