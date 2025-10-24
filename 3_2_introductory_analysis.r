# AA - Case Study. Code written by Jeremy Tu - jtu5
# Kaggle: https://www.kaggle.com/competitions/favorita-grocery-sales-forecasting/overview

rm(list=ls());gc();cat('\014');

library(dygraphs)
library(fpp3)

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

# Let's do STL analysis again
train = fst:::read_fst(paste0(path, 'train', '_clean.fst'), as.data.table = T)
setkey(train, store_nbr, item_nbr, date)

train_agg = train[, .(unit_sales = sum(unit_sales, na.rm = T)), .(date)]
train_agg_ts = tsibble:::as_tsibble(train_agg, index = date)

gaps = tsibble:::scan_gaps(train_agg_ts) #we have gaps in Christmas
# we need to add these gaps back into the train master
train_ts = tsibble:::as_tsibble(train, index = date, key = c(store_nbr, item_nbr))
# gaps = tsibble:::scan_gaps(train_ts)
train_ts = tsibble:::fill_gaps(train_ts, unit_sales = 0)
train_ts = tidyr:::replace_na(train_ts, list(onpromotion = 0))
train = as.data.table(train_ts)

fst:::write_fst(train, paste0(path, "train_clean.fst"))

#Now let's do STL analysis
# do STL Decomposition
train_agg = train[, .(unit_sales = sum(unit_sales, na.rm = T)), .(date)]
train_agg_ts = tsibble:::as_tsibble(train_agg, index = date)
train_stl = train_agg_ts %>% model(stl = STL(unit_sales ~ trend(window = 720) + season(window = "periodic"), robust = T))

# Extract separate components
train_cmp = components(train_stl)
autoplot(train_cmp) +
  geom_vline(xintercept = as.numeric(as.Date(cut(train_cmp$date, "month"))),
             line_type = "dotted", color = "gray") +
  scale_x_date(date_labels = "%b %Y", date_breaks = "3 month") +
  labs(x = "Date", y = "Value", title = "STL Decomposition")

# Let's do transformations to our data so we get less of a variance in our sales
# we need to do this at the main level first before we aggergate
lambda = features(train_ts, unit_sales, feature = guerrero) # takes a long time to run, probably better to aggregate to Item-level.

train_ilvl = train[, .(unit_sales = sum(unit_sales, na.rm = T),
                       onpromo_count = sum(onpromotion, na.rm = T)), .(date, item_nbr)]

fst:::write_fst(train_ilvl, paste0(path, "trainilvl.fst"))

train_ilvl = tsibble:::as_tsibble(train_ilvl, index = date, key = item_nbr)
lambda = features(train_ilvl, unit_sales, feature = guerrero)
summarise(lambda, mean(lambda_guerrero, na.rm = T)) # Lambda = 0.197. Let's use this value.

lambda = 0.01
train_ilvl$bc_unit_sales = box_cox(train_ilvl$unit_sales, lambda)

# We can use differencing to remove the trend component using lag 1
# Removes long term movement
train_ilvl$boxcox_diff = train_ilvl$bc_unit_sales - lag(train_ilvl$bc_unit_sales)
train_ilvl$boxcox_diff = replace_na(train_ilvl$boxcox_diff, 0)
# Plot boxcox, after boxcox + diff
# Aggregate table
train_ilvl_agg = summarise(index_by(train_ilvl, date), 
                           bc_unit_sales = sum(bc_unit_sales, na.rm = T),
                           bc_unit_sales_diff = sum(boxcox_diff, na.rm = T))
train_ilvl_aggdt = as.data.table(train_ilvl_agg)

{ 
  plt1 = dygraph(train_ilvl_aggdt[, .(date, bc_unit_sales)]
                , width = "100%"
                , height = 650
                , main = paste0("Box Cox Transformation: Lambda = ", lambda)) %>%
    dyOptions(colors = c('black')) %>%
    dyAxis("y", valueRange = c(-100000, 50000))
  
  plt2 = dygraph(train_ilvl_aggdt[, .(date, bc_unit_sales_diff)]
                 , width = "100%"
                 , height = 650
                 , main = "After Differencing") %>%
    dyOptions(colors = c('black')) %>%
    dyAxis("y", valueRange = c(-50000, 50000))
  
  plt_obj=list(plt1, plt2)
  htmltools::browsable(htmltools::tagList(plt_obj)) %>% show()
}