# AA - Case Study. Code written by Jeremy Tu - jtu5
# Kaggle: https://www.kaggle.com/competitions/favorita-grocery-sales-forecasting/overview
rm(list=ls());gc();cat('\014');
options(scipen = 999)

library(dygraphs)

path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'

master = fst:::read_fst(paste0(path, 'master_data.fst'), as.data.table = T)
setkey(master, store_nbr, item_nbr, date)

holidays = fst:::read_fst(paste0(path, 'holidays_events_clean.fst'), as.data.table = T)
setkey(holidays, date)

# Feature Adding
train_set = master[, .(unit_sales = sum(unit_sales, na.rm = T)), .(date, item_nbr, onpromotion, family, class, perishable)] # Aggregate to item/day level

# Let's add in our features (i.e Year, Month, DOTW, target variable)
train_set$year = year(train_set$date)
train_set$month = month(train_set$date)
train_set$weekno = week(train_set$date)
train_set$dotw = weekdays(train_set$date)

# let's add our target as it is a shift of data.
# Target is 15 days as per the prompt (test data)
# First we need to set the order
setorder(train_set, item_nbr, date)
train_set[, target := shift(unit_sales, n = 15, type = "lead"), by = item_nbr]

# Add lag
train_set[, lag_1 := shift(unit_sales, n = 1, type = "lag"), by = item_nbr]
train_set[, lag_7 := shift(unit_sales, n = 7, type = "lag"), by = item_nbr]

# Cut down our data to 2 years
train = train_set[date >= "2015-01-01" & date <= "2017-01-01"]

# Add Holidays. As it is large, let's try just a binary 1 or 0 for holiday, 1 or 0 for Event, Additional, WOrk Day, Bridge
holiday_vector = ifelse(
  train$date %in% holidays$date & holidays$type[match(train$date, holidays$date)] == "Holiday", 1, 0
)

train$holiday = holiday_vector

event_vector = ifelse(
  train$date %in% holidays$date & holidays$type[match(train$date, holidays$date)] == "Event", 1, 0
)

train$event = event_vector 

additional_vector = ifelse(
  train$date %in% holidays$date & holidays$type[match(train$date, holidays$date)] == "Additional", 1, 0
)

train$additional = additional_vector

bridgework_vector = ifelse(
  train$date %in% holidays$date & holidays$type[match(train$date, holidays$date)] == "Bridge", 1, 0
)

train$bridgework = bridgework_vector

# split to a train set and a validate set
train_data = train[date < max(date) - 14]
validate_data = train[date >= max(date) - 14]


# Random Forest Model
model = randomForest::randomForest(
  target ~ dotw + lag_1 + lag_7 + onpromotion + event,
  data = train_data,
  ntree = 100, 
  mtry = 1,
  importance = TRUE
)

## Validation -> against TARGET
validate_data[, PRED := predict(model, newdata = validate_data)]

validate_data_day = validate_data[, .(target = sum(target, na.rm = T),
                                      PRED = sum(PRED, na.rm = T)), .(date)]

rmse = round(MLmetrics:::RMSE(validate_data_day$PRED, validate_data_day$target),2)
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
