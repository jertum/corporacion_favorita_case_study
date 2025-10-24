# AA - Case Study. Code written by Jeremy Tu - jtu5
# Kaggle: https://www.kaggle.com/competitions/favorita-grocery-sales-forecasting/overview

rm(list=ls());gc();cat('\014');

# Libraries
library(fst)

# Read in csv data and convert to parquet
path = '/proj/analytics/store/jtu5/Work/Case Study/Data/'

holidays_events_dt <- fread(paste0(path, 'holidays_events', '.csv'))
write_fst(holidays_events_dt, paste0(path, 'holidays_events', '.fst'))

items_dt  <- fread(paste0(path, 'items', '.csv'))
write_fst(items_dt, paste0(path, 'items', '.fst'))

oil_dt <- fread(paste0(path, 'oil', '.csv'))
write_fst(oil_dt, paste0(path, 'oil', '.fst'))

stores_dt <- fread(paste0(path, 'stores', '.csv'))
write_fst(stores_dt, paste0(path, 'stores', '.fst'))

test_dt <- fread(paste0(path, 'test', '.csv'))
write_fst(test_dt, paste0(path, 'test', '.fst'))

train_dt <- as.data.table(read.csv(paste0(path, 'train', '.csv')))
write_fst(train_dt, paste0(path, 'train', '.fst'))

transactions_dt <- fread(paste0(path, 'transactions', '.csv'))
write_fst(transactions_dt, paste0(path, 'transactions', '.fst'))
