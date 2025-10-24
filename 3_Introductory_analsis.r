# AA - Case Study. Code written by Jeremy Tu - jtu5
# Kaggle: https://www.kaggle.com/competitions/favorita-grocery-sales-forecasting/overview
rm(list=ls());gc();cat('\014');

library(dygraphs)
library(fpp3)

# Read in data
path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'

train = fst:::read_fst(paste0(path, 'train', '_clean.fst'), as.data.table = T)
setkey(train, store_nbr, item_nbr, date)

items = fst:::read_fst(paste0(path, 'items', '.fst'), as.data.table = T)
setkey(items, item_nbr)

oil = fst:::read_fst(paste0(path, 'oil', '_clean.fst'), as.data.table = T)
setkey(oil, date)

stores = fst:::read_fst(paste0(path, 'stores', '.fst'), as.data.table = T)
setkey(stores, store_nbr)

transactions = fst:::read_fst(paste0(path, 'transactions', '_clean.fst'), as.data.table = T)
setkey(transactions, date, store_nbr)

holidays_events = fst:::read_fst(paste0(path, 'holidays_events', '_clean.fst'), as.data.table = T)
setkey(holidays_events, date, locale_name)

# Aggregate train to item-day level
train_sales = train[return_flag == 0, .(unit_sales = sum(unit_sales, na.rm = T)), .(date)]
train_returns = train[return_flag == 1, .(unit_sales = sum(unit_sales, na.rm = T)), .(date)]
range(train$date)

# Graph total sales
{
  # Changing y-axis to millions
  custom_y_axis = "function(d) { return (d/1000000); }"
  
  plt.title = paste0("Total Sales between ", range(train_agg$date)[1], " to ", range(train_agg$date)[2])
  main_pt = dygraph(train_agg
                    , width = "100%"
                    , height = 650
                    , main = plt.title) %>%
    dyLegend(width = 400, show = "always") %>%
    dyOptions(colors = c('black')) %>%
    dyAxis("y", label = "Total Sales (Millions)", axisLabelFormatter = custom_y_axis)
  plt_obj = list(main_pt)
  htmltools::browsable(htmltools::tagList(plt_obj)) %>% show()
}


# Graph Oil
{
  # Changing y-axis to millions
  
  plt.title = paste0("Oil Prices between ", range(oil_filled$date)[1], " to ", range(oil_filled$date)[2])
  main_pt = dygraph(oil_filled
                    , width = "100%"
                    , height = 650
                    , main = plt.title) %>%
    dyLegend(width = 400, show = "always") %>%
    dyOptions(colors = c('black'))
  plt_obj = list(main_pt)
  htmltools::browsable(htmltools::tagList(plt_obj)) %>% show()
}


# Graph Oil and Total Sales for the same date range
{
  start_date = min(train$date)
  end_date = max(train$date)
  # Changing y-axis to millions
  custom_y_axis_sales = "function(d) { return (d/1000000); }"
  
  plt.title = paste0("Comparing Sales, Returns, and Oil between ", start_date, " to ", end_date)
  
  sales_pt = dygraph(train_sales
                    , width = "100%"
                    , height = 450
                    , main = plt.title) %>%
    dyLegend(width = 400, show = "always") %>%
    dyOptions(colors = c('black')) %>%
    dyAxis("y", label = "Total Sales (Millions)", axisLabelFormatter = custom_y_axis_sales)
  
  custom_y_axis_returns = "function(d) { return (d/10000); }"
  
  returns_pt = dygraph(train_returns
                     , width = "100%"
                     , height = 450
                     , main = plt.title) %>%
    dyLegend(width = 400, show = "always") %>%
    dyOptions(colors = c('black')) %>%
    dyAxis("y", label = "Total Returns (Ten Thousands)", axisLabelFormatter = custom_y_axis_returns)
  
  oil_pt = dygraph(oil[between(oil$date, start_date, end_date)]
                   , width = "100%"
                   , height = 450) %>%
    dyLegend(width = 400, show = "always") %>%
    dyOptions(colors = c('black')) %>%
    dyAxis("y", label = "Oil Price")
  
  plt_obj = list(sales_pt, returns_pt, oil_pt)
  htmltools::browsable(htmltools::tagList(plt_obj)) %>% show()
}

# Let's look at STL using feasts of just the sales to find trends
# FIrst let's create a tsibble
{
train_sales_ts = tibble(date = train_sales$date
                        , sales = train_sales$unit_sales)
train_sales_ts = as_tsibble(train_sales_ts, index = date)

# Check if this has gaps
gaps = scan_gaps(train_sales_ts) #we have gaps in Christmas
train_sales_ts = fill_gaps(train_sales_ts, sales = 0)

# do STL Decomposition
train_sales_stl = train_sales_ts %>% model(stl = STL(sales ~ season(window = "periodic"), robust = T))

# Extract separate components
train_sales_cmps = components(train_sales_stl)

# let's graph this
autoplot(train_sales_cmps) +
  geom_vline(xintercept = as.numeric(as.Date(cut(train_sales_cmps$date, "month"))),
             line_type = "dotted", color = "gray") +
  scale_x_date(date_labels = "%b %Y", date_breaks = "3 month") +
  labs(x = "Date", y = "Value", title = "STL Decomposition")

# This is good, but there is high noise. Most likely due to 0 sales in Christmas. 
# Let's interpolate these values, and we can set them to 0 AFTER forecasting.
train_sales_ts = mutate(train_sales_ts, sales = ifelse(sales == 0, NA, sales))
train_sales_ts = mutate(train_sales_ts, sales = imputeTS::na_interpolation(sales))

# Let's also remove the last entry as it won't help in forecasting.
train_sales_ts = filter(train_sales_ts, train_sales_ts$date != as.Date("2017-03-09"))

# Add these features back into the main dataset train_sales and save as data table
# First fill gaps
train_sales_save = as.data.table(train_sales_ts)
fst:::write_fst(train_sales_save, paste0(path, "train_sales_clean.fst"))
}

# Lag/Autocorrelation
{
  # To start lag, we need to look at Y M W Day of week as well
  # Let's do this in the new train_sales_clean.fst we saved as it is smaller to work with.
  train_sales = fst:::read_fst(paste0(path, 'train_sales_clean.fst'), as.data.table = T)
  train_sales$Year = year(train_sales$date)
  train_sales$Month = month(train_sales$date)
  train_sales$WeekNo = week(train_sales$date)
  train_sales$DOTW = wday(train_sales$date, label = T)
  
  # Convert back to tsibble
  train_sales_ts = as_tsibble(train_sales, index = date)
  
  gg_lag(train_sales_ts,sales, geom = "point", lags = c(1, 7, 15, 30, 31, 365)) +
  scale_color_manual(values = c("#0033A0", "#FF6600", "#009900", "#CC0000", "#FFCC00", "#4B4B4B", "#008080"))
  
  # Lets plot Autocorrelation
  ACF(train_sales_ts, sales, lag_max = 9) %>% autoplot() + labs(title = "Autocorrelation of sales daily")
  train_sales_ts%>% ACF(difference(sales)) %>% autoplot() + labs(title = "Differenced ACF of sales daily")
}
