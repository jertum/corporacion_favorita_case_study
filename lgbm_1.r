# AA - Case Study. Code written by Jeremy Tu - jtu5
# Kaggle: https://www.kaggle.com/competitions/favorita-grocery-sales-forecasting/overview

rm(list=ls());gc();cat('\014');

library(dygraphs)
library(fpp3)
options(scipen = 999)
library(lightgbm)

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

NWRMSLE = function(data){
  # Add Weight to data
  data$weight = ifelse(data$perishable == 1, 1.25, 1)
  # first we need to calculate log differences
  data[, logdiff := (log(data$PRED + 1) - log(data$unit_sales + 1))^2]
  
  # Calculate weighted sum of squared log errors
  wi_logdiff = sum(data$weight * data$logdiff)
  
  # calcualte sum of the weights
  wi = sum(data$weight)
  
  NWRMSLE = sqrt(wi_logdiff/wi)
  return(NWRMSLE)
}

path = '/proj/analytics/store/jtu5/Work/Case Study/Data/ModelData/'
train_data = fst:::read_fst(paste0(path, 'train_data_1.fst'), as.data.table = T)
validate_data = fst:::read_fst(paste0(path, 'validate_data_1.fst'), as.data.table = T)
test_data = fst:::read_fst(paste0(path, 'test_data_1.fst'), as.data.table = T)


xtrain = train_data[, .(year, month, weekno, dotw, is_WEEKEND, lag_7, promo_num, perishable, is_GROCERY_I, item_nbr, 
                        is_BEVERAGES, is_CLEANING, is_PRODUCE, dcoilwtico, is_HOLIDAY, is_EVENT, is_ADDITIONAL, is_LOCAL, is_NATIONAL, is_TERREMOTO, 
                        rollmean_3, rollmean_7, rollmean_15, rollmean_30)]
xtrain$item_nbr = as.factor(xtrain$item_nbr)
ytrain = train_data$unit_sales

# Create lgm dataset
lgm_train = lgb.Dataset(data = as.matrix(xtrain), label = ytrain, categorical_feature = "item_nbr")

params = list(
  objective = "regression",
  metric = "l2"
)

model = lgb.train(params, lgm_train, nrounds = 500)
