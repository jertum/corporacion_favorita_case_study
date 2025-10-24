# AA - Case Study. Code written by Jeremy Tu - jtu5
# Kaggle: https://www.kaggle.com/competitions/favorita-grocery-sales-forecasting/overview
rm(list=ls());gc();cat('\014');

path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'

train = fst:::read_fst(paste0(path, 'train', '_clean.fst'), as.data.table = T)
setkey(train, store_nbr, item_nbr, date)

# let's merge all relevant columns in
items = fst:::read_fst(paste0(path, 'items', '.fst'), as.data.table = T)
setkey(items, item_nbr)
items$item_nbr = as.factor(items$item_nbr)
train = left_join(train, items, by = "item_nbr")

stores = fst:::read_fst(paste0(path, 'stores', '.fst'), as.data.table = T)
setkey(stores, store_nbr)
train = left_join(train, stores, by = "store_nbr")

transactions = fst:::read_fst(paste0(path, 'transactions', '_clean.fst'), as.data.table = T)
setkey(transactions, date, store_nbr)
train = left_join(train, transactions, by = c("date", "store_nbr"))

# Check for duplicated rows
duperows = train[duplicated(train), ]
print(duperows) # None !

# Check returns and make 0
nrow(train[unit_sales < 0]) #6630. As there are not many, we can null this to 0
train[unit_sales < 0, unit_sales := 0]

# Let's look at quantiles to see outliers
percentiles = quantile(train$unit_sales, probs = seq(0, 1, by = 0.1))
print(percentiles)

#  0%    10%    20%    30%    40%    50%    60%    70%    80%    90%   100% 
# 0      1      1      2      3      4      5      7     11     18  89440 
# Here we can see we want to remove the one that is super high from our data set as it will skew results.
# Let's plot this outlier
outlier_item = 1976284

main_pt = dygraph(train[item_nbr == outlier_item, .(date, unit_sales)]
                  , width = "100%"
                  , height = 650
                  , main = paste0("Sales for outlier item ", outlier_item)) %>%
  dyLegend(width = 400, show = "always") %>%
  dyOptions(colors = c('black', 'red')) %>%
  dyAxis("y", label = "Total Sales (Millions)", axisLabelFormatter = custom_y_axis)
plt_obj = list(main_pt)
htmltools::browsable(htmltools::tagList(plt_obj)) %>% show()

fst:::write_fst(train, paste0(path, "master_data.fst"))

# This needs to be removed, set all unit sales on this day for this item to 0.
train[item_nbr == 1976284 & date == "2016-10-07", unit_sales := 0]

outlier_item = 841842
train[item_nbr == 841842 & date == "2016-04-21" & store_nbr == 20, unit_sales := 0]

# Load in master data after saving previous
master = fst:::read_fst(paste0(path, 'master_data.fst'), as.data.table = T)
setkey(master, store_nbr, item_nbr, date)



holidays = fst:::read_fst(paste0(path, 'holidays_events_clean.fst'), as.data.table = T)

holidays[transferred == 1 | type == "Transfer"]$date = as.Date(c("2012-10-12", "NA", "2013-10-11", "NA", "2014-10-10", "NA", "2016-05-27", "NA", "NA", "2016-07-24", "2016-08-12", 
                       "NA", "2017-01-02", "NA", "2017-04-13", "NA", "2017-05-26", "NA", "2017-08-11", "NA", "2017-09-29", "NA",
                       "2017-12-08", "NA"))

holidays = holidays[!is.na(date)]

holidays = holidays[transferred != 1, ]

fst:::write_fst(holidays, paste0(path, "holidays_events_clean.fst"))

# Let's add holidays into master