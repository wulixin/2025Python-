# BUSINESS SCIENCE R TIPS ----
# R-TIP 85 | INTRODUCING GT SUMMARYTOOLS: ANALYZE DATA FASTER WITH R (PART 2) ----

# LIBRARIES & DATA ----

library(tidyverse)
library(gt)
library(gtExtras)
library(summarytools)

# DATASETS:
library(readxl)
dataStocks<-read_excel('//Users//wulixin//Desktop//股票行情.xlsx',sheet="股票行情")

str(dataStocks)

stock_data_tbl<-dataStocks%>%select(交易日期,证券简称,今收)
stock_data_tbl$交易日期<-ymd(stock_data_tbl$交易日期)
stock_data_tbl$今收<-as.numeric(stock_data_tbl$今收)

stock_data_tbl %>%
  gt_plt_summary("Stock Data Summary") %>%
  gtExtras::gt_theme_538()

# 2.0 SUMMARYTOOLS DF SUMMARY ----

summarytools::dfSummary(stock_data_tbl) %>% stview()
