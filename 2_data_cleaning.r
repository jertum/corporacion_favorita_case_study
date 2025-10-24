# AA - Case Study. Code written by Jeremy Tu - jtu5
# Kaggle: https://www.kaggle.com/competitions/favorita-grocery-sales-forecasting/overview

rm(list=ls());gc();cat('\014');

# Read in data and clean up
# Setkey is used for efficiency purposes just in case it is required
path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'

# Train
train = fst:::read_fst(paste0(path, 'train', '.fst'), as.data.table = T)
setkey(train, store_nbr, item_nbr, date)

train[, id := NULL] # Remove ID as it is not required
train = train[!is.na(store_nbr)] # remove row where data is not filled properly
train$date = as.Date(train$date, format = "%Y-%m-%d") # convert to date format
train[, onpromotion := ifelse(onpromotion == "" | onpromotion == FALSE, 0, 1)] # convert promos to 1 or 0
train$return_flag = ifelse(train$unit_sales < 0, 1, 0)

fst:::write_fst(train, paste0(path, "train_clean.fst"))

# Test
test = fst:::read_fst(paste0(path, 'test', '.fst'), as.data.table = T)
setkey(test, store_nbr, item_nbr, date)

test[, id := NULL]
test$date = as.Date(test$date, format = "%Y-%m-%d")
test[, onpromotion := ifelse(onpromotion == "" | onpromotion == FALSE, 0, 1)]
fst:::write_fst(test, paste0(path, "test_clean.fst"))

# Oil
oil = fst:::read_fst(paste0(path, 'oil', '.fst'), as.data.table = T)
setkey(oil, date)

oil$date = as.Date(oil$date, format = "%Y-%m-%d")
oil = tidyr::complete(oil, date = seq(min(oil$date), max(oil$date), by = "day")) # Fill in Gaps
oil$dcoilwtico = imputeTS::na_interpolation(oil$dcoilwtico) # Interpolate missing data
oil = as.data.table(oil)
fst:::write_fst(oil, paste0(path, "oil_clean.fst"))

# Stores
stores = fst:::read_fst(paste0(path, 'stores', '.fst'), as.data.table = T)
setkey(stores, store_nbr)

# Items
items = fst:::read_fst(paste0(path, 'items', '.fst'), as.data.table = T)
setkey(items, item_nbr)

# Holidays and Events
holidays_events = fst:::read_fst(paste0(path, 'holidays_events', '.fst'), as.data.table = T)
setkey(holidays_events, date)

holidays_events$date = as.Date(holidays_events$date, format = "%Y-%m-%d")
holidays_events[, transferred := ifelse(transferred == FALSE, 0, 1)]
fst:::write_fst(holidays_events, paste0(path, "holidays_events_clean.fst"))

# Transactions
transactions = fst:::read_fst(paste0(path, 'transactions', '.fst'), as.data.table = T)
setkey(transactions, date, store_nbr)

transactions$date = as.Date(transactions$date, format = "%Y-%m-%d")
fst:::write_fst(transactions, paste0(path, 'transactions_clean.fst'))
