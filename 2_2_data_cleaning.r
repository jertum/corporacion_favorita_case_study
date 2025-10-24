# AA - Case Study. Code written by Jeremy Tu - jtu5
# Kaggle: https://www.kaggle.com/competitions/favorita-grocery-sales-forecasting/overview

rm(list=ls());gc();cat('\014');

library(dygraphs)

# Functions
quickgraph = function(data, title, label = NULL){
  plt.title = title
  plt = dygraph(data
                , width = "100%"
                , height = 650
                , main = plt.title) %>%
    dyOptions(colors = c('black')) %>%
    dyAxis("y", label = label)
  plt_obj=list(plt)
  htmltools::browsable(htmltools::tagList(plt)) %>% show()
}

# Read in data and clean up
# Setkey is used for efficiency purposes just in case it is required
path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'

# Train
train = fst:::read_fst(paste0(path, 'train', '.fst'), as.data.table = T)
setkey(train, store_nbr, item_nbr, date)

train_agg = train[, .(unit_sales = sum(unit_sales, na.rm = T)), .(date)]
quickgraph(train_agg, "Total Sales")

# Clean train data
train[, id := NULL] # Remove ID as it is not required
train$date = as.Date(train$date) # convert to date format
train[, onpromotion := ifelse(onpromotion == "" | onpromotion == FALSE, 0, 1)] # convert promos to 1 or 0

fst:::write_fst(train, paste0(path, "train_clean.fst"))

# Transaction
transactions = fst:::read_fst(paste0(path, 'transactions', '.fst'), as.data.table = T)
setkey(transactions, date, store_nbr)

transactions$date = as.Date(transactions$date)

fst:::write_fst(transactions, paste0(path, "transactions_clean.fst"))

transactions_agg = transactions[, .(transactions = sum(transactions, na.rm = T)), .(date)]
quickgraph(transactions_agg, "Total Transactions")

transactions_agg_month = transactions_agg[, .(transactions = sum(transactions, na.rm = T)), by = .(date= as.yearmon(date))]
quickgraph(transactions_agg_month, "Monthly Transactions")

transactions_agg_year = transactions_agg[, .(transactions = sum(transactions, na.rm = T)), by = .(date = year(date))]
quickgraph(transactions_agg_year, "Yearly Transactions")

# Holiday
# Holidays and Events
holidays = fst:::read_fst(paste0(path, 'holidays_events', '.fst'), as.data.table = T)
setkey(holidays, date)
holidays[, transferred := ifelse(transferred == FALSE, 0, 1)]

ggplot(holidays, aes(x = type)) + geom_bar() + labs(title = "Total count of Holiday Type", x = "Holiday Type", y = "Count")
ggplot(holidays, aes(x = locale)) + geom_bar() + labs(title = "Total count of Locale", x = "Holiday Type", y = "Count")

holidays[transferred == 1 | type == "Transfer"]$date = as.Date(c("2012-10-12", "NA", "2013-10-11", "NA", "2014-10-10", "NA", "2016-05-27", "NA", "NA", "2016-07-24", "2016-08-12", 
                                                                 "NA", "2017-01-02", "NA", "2017-04-13", "NA", "2017-05-26", "NA", "2017-08-11", "NA", "2017-09-29", "NA",
                                                                 "2017-12-08", "NA"))
holidays = holidays[!is.na(date)]
holidays = holidays[transferred != 1, ]
holidays = holidays[, transferred := NULL]
fst:::write_fst(holidays, paste0(path, "holidays_clean.fst"))

# Oil
oil = fst:::read_fst(paste0(path, 'oil', '.fst'), as.data.table = T)
setkey(oil, date)

oil$date = as.Date(oil$date, format = "%Y-%m-%d")
quickgraph(oil, "Oil Prices")

oil = tidyr::complete(oil, date = seq(min(oil$date), max(oil$date), by = "day")) # Fill in Gaps
oil$dcoilwtico = imputeTS::na_interpolation(oil$dcoilwtico) # Interpolate missing data
oil = as.data.table(oil)
fst:::write_fst(oil, paste0(path, "oil_clean.fst"))
