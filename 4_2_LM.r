# AA - Case Study. Code written by Jeremy Tu - jtu5
# Kaggle: https://www.kaggle.com/competitions/favorita-grocery-sales-forecasting/overview

rm(list=ls());gc();cat('\014');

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

# Read in data and clean up
# Setkey is used for efficiency purposes just in case it is required
path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'

train = fst:::read_fst(paste0(path, 'train', '_clean.fst'), as.data.table = T)
setkey(train, item_nbr, date)

train = train[, .(unit_sales = sum(unit_sales, na.rm = T)), .(date)]
fst:::write_fst(train, paste0(path, "trainsls.fst"))

# Lag plot
train$Year = year(train$date)
train$Month = month(train$date)
train$WeekNo = week(train$date)
train$DOTW = wday(train$date, label = T)

# Convert back to tsibble
traints = as_tsibble(train, index = date)

gg_lag(traints, unit_sales, geom = "point", lags = c(1, 2, 3, 4, 5, 6, 7)) +
  scale_color_manual(values = c("#0033A0", "#FF6600", "#009900", "#CC0000", "#FFCC00", "#4B4B4B", "#008080"))

# ACF
# Lets plot Autocorrelation
ACF(traints, unit_sales, lag_max = 31) %>% autoplot() + labs(title = "Autocorrelation of sales daily")
traints%>% ACF(difference(unit_sales)) %>% autoplot() + labs(title = "Differenced ACF of sales daily")


# onPromotion
train_promo_sales = train[, .(unit_sales = sum(unit_sales, na.rm = T)), .(date, onpromotion)]
train_promo_sales$onpromo = ifelse(train_promo_sales$onpromotion == 1, train_promo_sales$unit_sales, NA)
train_promo_sales$notonpromo = ifelse(train_promo_sales$onpromotion == 0, train_promo_sales$unit_sales, NA)
  
plt = dygraph(train_promo_sales[, .(date, onpromo, notonpromo)]
              , width = "100%"
              , height = 650
              , main = "Total sales for promotional items") %>%
  dyOptions(drawPoints = T, pointSize = 3, strokeWidth = 0, colors = c('black', 'red'))


plt_obj=list(plt)
htmltools::browsable(htmltools::tagList(plt)) %>% show()

# heatmap for onpromo
install.packages("pheatmap")
train_promopack = train[, .(onpromotion_rolled = sum(onpromotion, na.rm = T),
                            unit_sales = sum(unit_sales, na.rm = T)), .(date, store_nbr)] %>% mutate(ID = row_number())
correlation = cor(train_promopack[, .(store_nbr, onpromotion_rolled, unit_sales, ID)])
pheatmap:::pheatmap(correlation, display_numbers = T, color = colorRampPalette(c("#0033A0", "white", "firebrick3"))(100), 
                    main = "Correlation for All Dates",
                    number_color = "black")

correlation = cor(train_promopack[date >= "2014-04-06", .(store_nbr, onpromotion_rolled, unit_sales, ID)])
pheatmap:::pheatmap(correlation, display_numbers = T, color = colorRampPalette(c("#0033A0", "white", "firebrick3"))(100), 
                    main = "Correlation for date >= 2014-04-06",
                    number_color = "black")

#Agg to Family level
items = fst:::read_fst(paste0(path, 'items', '.fst'), as.data.table = T)
setkey(items, item_nbr)

train_witems = left_join(train, items[, .(item_nbr, family)], by = "item_nbr")
train_witems = train_witems[, .(onpromotion_rolled = sum(onpromotion, na.rm = T),
                                unit_sales = sum(unit_sales, na.rm = T)), .(date, store_nbr, family)] %>% mutate(ID = row_number()) %>% mutate(family_num = dense_rank(family))

correlation = cor(train_witems[date >= "2014-04-06", .(store_nbr, onpromotion_rolled, unit_sales, family_num,  ID)])
pheatmap:::pheatmap(correlation[1:4, 1:4], display_numbers = T, color = colorRampPalette(c("#0033A0", "white", "firebrick3"))(100), 
                    main = "Correlation for date >= 2014-04-06",
                    number_color = "black")

# numebnr of promotions in each family
familypromos = train_witems[, .(onpromotion = sum(onpromotion_rolled, na.rm = T)), .(family)]
ggplot(familypromos, aes(x = family, y = onpromotion)) +
  geom_bar(stat = "identity", fill = "firebrick3") +
  labs(title = "Number of promotions per family", x = "Family", y = "Promotions") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))


familypromos_day = train_witems[, .(onpromotion = sum(onpromotion_rolled, na.rm = T)), .(date, family)]
familypromos_day$GROCERY_I = ifelse(familypromos_day$family == "GROCERY I", familypromos_day$onpromotion, NA)
familypromos_day$BEVERAGES = ifelse(familypromos_day$family == "BEVERAGES", familypromos_day$onpromotion, NA)
familypromos_day$CLEANING = ifelse(familypromos_day$family == "CLEANING", familypromos_day$onpromotion, NA)
familypromos_day$PRODUCE = ifelse(familypromos_day$family == "PRODUCE", familypromos_day$onpromotion, NA)

no_items_gro = nrow(unique(items[family == "GROCERY I"]$item_nbr))

plt = dygraph(familypromos_day[, .(date, GROCERY_I, BEVERAGES, PRODUCE, CLEANING)]
              , width = "100%"
              , height = 650
              , main = "Number of Promotions per Category") %>%
  dyOptions(drawPoints = FALSE, strokeWidth = 2, connectSeparatedPoints = T, colors = c('black', 'red', '#008080', 'darkgreen')) 

plt_obj=list(plt)
htmltools::browsable(htmltools::tagList(plt)) %>% show()

familysales = train_witems[, .(unit_sales = sum(unit_sales, na.rm = T)), .(family)]
ggplot(familysales, aes(x = family, y = unit_sales)) +
  geom_bar(stat = "identity", fill = "firebrick3") +
  labs(title = "Number of sales per family", x = "Family", y = "Sales") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

familysales_day = train_witems[, .(unit_sales = sum(unit_sales, na.rm = T)), by = .(date = as.yearmon(date), family)]
familysales_day$GROCERY_I = ifelse(familysales_day$family == "GROCERY I", familysales_day$unit_sales, NA)
familysales_day$BEVERAGES = ifelse(familysales_day$family == "BEVERAGES", familysales_day$unit_sales, NA)
familysales_day$PRODUCE = ifelse(familysales_day$family == "PRODUCE", familysales_day$unit_sales, NA)
familysales_day$CLEANING = ifelse(familysales_day$family == "CLEANING", familysales_day$unit_sales, NA)

plt = dygraph(familysales_day[, .(date, GROCERY_I, BEVERAGES, PRODUCE, CLEANING)]
              , width = "100%"
              , height = 650
              , main = "Number of Sales per Category") %>%
  dyOptions(drawPoints = T, strokeWidth = 1, connectSeparatedPoints = T, colors = c('black', 'red', '#008080', 'darkgreen')) 

plt_obj=list(plt)
htmltools::browsable(htmltools::tagList(plt)) %>% show()


# Stores
train_store = train[, .(unit_sales = sum(unit_sales, na.rm = T)), .(date, store_nbr, onpromotion)]

# join store data
stores = fst:::read_fst(paste0(path, 'stores', '.fst'), as.data.table = T)
setkey(stores, store_nbr)

train_store = left_join(train_store, stores, by = "store_nbr")

# Total sales by store
top_stores = c(44, 45, 47,3,49,46,48,51,8,50,11,7,9,6,24)
train_store_top = train_store[store_nbr %in% top_stores, .(unit_sales = sum(unit_sales, na.rm = T)), .(store_nbr, city, state, type, cluster)]
train_store_top$store_name = as.character(paste0(train_store_top$store_nbr, " - ", train_store_top$city))
train_store_top$store_name = forcats:::fct_reorder(train_store_top$store_name, train_store_top$unit_sales, .desc = T)

ggplot(train_store_top[order(-unit_sales)], aes(x = store_name, y = unit_sales)) +
  geom_bar(stat = "identity", fill = "firebrick3") +
  labs(title = "Sales by Store", x = "Store Number", y = "Unit Sales") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

top3sales = train_store[store_nbr %in% c(44, 50, 24), .(unit_sales = sum(unit_sales, na.rm = T)), .(date, store_nbr)]
top3sales$fortyfour = ifelse(top3sales$store_nbr == 44, top3sales$unit_sales, NA)
top3sales$fifty = ifelse(top3sales$store_nbr == 50, top3sales$unit_sales, NA)
top3sales$twfour = ifelse(top3sales$store_nbr == 24, top3sales$unit_sales, NA)


plt = dygraph(top3sales[, .(date, fortyfour, fifty, twfour)]
              , width = "100%"
              , height = 650
              , main = "Number of Sales per Category") %>%
  dyOptions(drawPoints = F, strokeWidth = 1, connectSeparatedPoints = T, colors = c('black', 'red', '#008080', 'darkgreen')) 

plt_obj=list(plt)
htmltools::browsable(htmltools::tagList(plt)) %>% show()

# Cluster
train_store_cluster = quicksplit(train_store, c("cluster"))
ts_cluster_agg = train_store_cluster[, .(unit_sales = sum(unit_sales, na.rm = T)), .(cluster)][order(-unit_sales)]
ts_cluster_agg$cluster = as.character(ts_cluster_agg$cluster)
ts_cluster_agg$cluster = forcats:::fct_reorder(ts_cluster_agg$cluster, ts_cluster_agg$unit_sales, .desc = T)
ggplot(ts_cluster_agg[order(-unit_sales)], aes(x = cluster, y = unit_sales)) +
  geom_bar(stat = "identity", fill = "firebrick3") +
  labs(title = "Sales by Cluster", x = "Cluster", y = "Unit Sales") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

top3cluster = quicksplit(train_store[cluster %in% c(14, 6, 8)], c('cluster'))
top3cluster$fourteen = ifelse(top3cluster$cluster == 14, top3cluster$unit_sales, NA)
top3cluster$six = ifelse(top3cluster$cluster == 6, top3cluster$unit_sales, NA)
top3cluster$eight = ifelse(top3cluster$cluster == 8, top3cluster$unit_sales, NA)
quickgraph(top3cluster[, .(date, fourteen, six, eight)], "Top 3 Cluster Sales", c('date', 'fourteen', 'six', 'eight'))

# Type
ts_type = quicksplit(train_store, c("type"))

ts_type_agg = ts_type[, .(unit_sales = sum(unit_sales, na.rm = T)), .(type)][order(-unit_sales)]
ts_type_agg$type = as.character(ts_type_agg$type)
ts_type_agg$type = forcats:::fct_reorder(ts_type_agg$type, ts_type_agg$unit_sales, .desc = T)
ggplot(ts_type_agg[order(-unit_sales)], aes(x = type, y = unit_sales)) +
  geom_bar(stat = "identity", fill = "firebrick3") +
  labs(title = "Sales by Type", x = "Type", y = "Unit Sales") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))


# Oil Prices
toil = train[, .(unit_sales = sum(unit_sales, na.rm = T)), .(date)]
oil = fst:::read_fst(paste0(path, "oil_clean.fst"), as.data.table = T)
setkey(oil, date)

toil = left_join(toil, oil, by = "date")

plt = dygraph(toil
              , width = "100%"
              , height = 650
              , main = "Sales vs oil") %>%
  dyOptions(drawPoints = F, strokeWidth = 1, connectSeparatedPoints = T, colors = c('black', 'red', '#008080', 'darkgreen'))  %>%
  dySeries("dcoilwtico", label = "Oil Price", axis = "y2") %>%
  dyAxis("y", label = "Sales") %>%
  dyAxis("y2", label = "Oil Prices")
plt_obj=list(plt)
htmltools::browsable(htmltools::tagList(plt)) %>% show()

toil = toil %>% mutate(ID = row_number())

correlation = cor(toil[, .(unit_sales, dcoilwtico,  ID)])
pheatmap:::pheatmap(correlation[1:2, 1:2], display_numbers = T, color = colorRampPalette(c("#0033A0", "white", "firebrick3"))(100), 
                    main = "Correlation for Sales and Oil",
                    number_color = "black")
                    
# Transaction
trans = fst:::read_fst(paste0(path, "transactions_clean.fst"), as.data.table = T)
setkey(trans, date, store_nbr)

ttrans = train_store[, .(unit_sales = sum(unit_sales, na.rm = T)), .(date, store_nbr)]
ttrans = left_join(ttrans, trans, by = c("date", "store_nbr")) %>% mutate(ID = row_number())

correlation = cor(ttrans[, .(unit_sales, store_nbr, transactions, ID)])
pheatmap:::pheatmap(correlation[1:3, 1:3], display_numbers = T, color = colorRampPalette(c("#0033A0", "white", "firebrick3"))(100), 
                    main = "Correlation for Sales and Transactions",
                    number_color = "black")

# Perishable
items = fst:::read_fst(paste0(path, 'items', '.fst'), as.data.table = T)
setkey(items, item_nbr)

tperish = left_join(train, items, by = "item_nbr")

total_perish = tperish[, (unit_sales = sum(unit_sales, na.rm = T)), .(perishable)]
ggplot(total_perish, aes(x = perishable, y = V1)) +
  geom_bar(stat = "identity", fill = "firebrick3") +
  labs(title = "Sales by Perishable", x = "Perishable", y = "Unit Sales") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))
