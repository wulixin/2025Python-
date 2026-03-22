
library(tvthemes)
library(dygraphs)
library(ggplot2)
library(plotly)
library(highcharter)
library(ggvis)
library(ggmap)
#other packages
library(lubridate)
library(dplyr)
library(forcats)
library(MAPA)
library(magick)
library(nnfor)
library(data.table)
library(quantmod)
library(PerformanceAnalytics)
library(TTR)
library(nnfor)
library(forecast)
library(xts)
library(zoo)
library(PortfolioAnalytics)
library(Quandl)
library(astsa)
library(flexdashboard)
library(dplyr)
#finance packages 
library(readr)
library(devtools)
library(foreach)
library(Tushare)
library(lubridate)



## 分布全景视图

library(tvthemes)
library(lubridate)
library(forcats) 
library(proto)
library(ggmap)
library(DT)
library(highcharter)
library(viridisLite)
library(treemap)
library(flexdashboard)
library(RJSONIO)
library(dplyr)
library(tidyr)
library(tidyverse)
library(purrr)

pro <-pro_api(token ='fe8102bf83f5f83f6608aa46fa5e985c534c227786236a1192e5fd55')

stocks_names<-pro(api_name = 'stock_basic')

latest_week<-Sys.Date()-days(15)
latest_day<-Sys.Date()-days(1)
latest_week<-Sys.Date()-days(15)
latest_month<-Sys.Date()-days(30)
start_date<-Sys.Date()-days(552)
get_data<-function(ts_code){
  start_date=start_date
  data<-pro(api_name = 'daily', ts_code=ts_code, start_date=start_date)
}
##get basket stocks 
get_stock_prices <- function(ticker, return_format = "tibble", ...) {
  # Get stock prices
  stock_prices <- get_data(ts_code= ticker, ...)
  colnames(stock_prices)<-c("ts_code","Date","open","high","low","close","pre_close","change","pct_change","volume","amount")
  Date_new<-stock_prices$Date
  stock_prices_xts<-as.xts(OHLCV(stock_prices),order.by=ymd(stock_prices$Date))
  # Rename
  names(stock_prices_xts) <- c("Open", "High", "Low", "Close","Adjusted","Volume")
  # Return in xts format if tibble is not specified
  if (return_format == "tibble") {
    stock_prices <- stock_prices_xts %>%
      as_tibble() %>%
      mutate(Date=ymd(Date_new))
  } else {
    stock_prices <- stock_prices_xts
  }
  stock_prices
}

##获取股票的反弹数据
get_log_returns<-function(data){
  data%>%
    mutate(Log.Returns=dailyReturn(as.xts(as.numeric(Close),order.by=Date),subset=NULL,type='arithmetic',leading=TRUE))%>%
    select(Date,Log.Returns)%>%
    as_tibble() }


## 行业/板块大势
library(Tushare)
dataprices = pro(api_name="daily",trade_date='20220824')

head(dataprices)

df_all<-dataprices%>%
  filter(pct_chg < 21)%>%
  left_join(stocks_names)%>%
  filter(ymd(list_date)>ymd('20200101'))

df_all$list_date<-ymd(df_all$list_date)

df_all$year<-year(df_all$list_date)
df_all$mon<-as.factor(paste('上市月份',month(df_all$list_date),seq=''))


treemap_data <- df_all%>%
  mutate(category = gsub(" ", "-", industry),
         subcategory = gsub(" ", "-", market),
         ratio=as.numeric(pct_chg),
         Volume=as.numeric(vol)) %>%
  select(category, subcategory,name,Volume,ratio)

library(viridis)
library(viridisLite)
hchart(
  data_to_hierarchical(treemap_data,c("category","subcategory","name"), size=Volume, 
                       colors =rev(viridis(6))),type = "treemap",allowDrillToNode = TRUE,tooltip = list(valueDecimals = FALSE)) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "上市公司行业分布",
           style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_size(height = 1000,width = 1500)


############时间维度 年、月 

treemap_data1 <- df_all%>%
  mutate(category = gsub(" ", "-", year),
         subcategory = gsub(" ", "-", mon),
         ratio=as.numeric(pct_chg),
         Volume=as.numeric(vol)) %>%
  select(category, subcategory,name,Volume,ratio)

hchart(
  data_to_hierarchical(treemap_data1,c("category","subcategory","name"), size=Volume, 
                       colors =rev(viridis(8))),type = "treemap",allowDrillToNode = TRUE,
  tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "全局作战操盘地图可视化",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "30px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 750,width = 1350)



####### 上市时间分组  ＋  区分行业  

df_all$Time<-as.numeric(today()-df_all$list_date)

df_all$Timegroup = as.factor(paste('上市时间区间',cut(df_all$Time, c(0, 15, 75, 300,700)),seq=''))


head(df_all$Timegroup)

treemap_data1 <- df_all%>%
  mutate(category = gsub(" ", "-",industry),
         subcategory = gsub(" ", "-",Timegroup),
         ratio=as.numeric(pct_chg),
         Volume=as.numeric(vol)) %>%
  select(category, subcategory,name,Volume,ratio)

##########THEME主题背景的设定
lvl_opts <-  list(
  list(
    level = 1,
    borderWidth = 2,
    borderColor = "brown",
    dataLabels = list(
      enabled = TRUE,
      align = "left",
      verticalAlign = "top",
      style = list(
        fontSize = "20px", 
        textOutline = FALSE,
        color = "red",
        fontWeight = "bold"
      )
    )
  ),
  list(
    level = 2,
    borderWidth = 2,
    borderColor = "white",
    colorVariation = list(key = "brightness", to = 0.250),
    dataLabels = list(enabled = TRUE,align = "right",
                      verticalAlign = "bottom",
    style = list(fontSize = "15px",
      textOutline = FALSE, 
      color = "red", 
      fontWeight = "blod")
  )
  ),
  list(
    level = 3,
    borderWidth = 2,
    borderColor = "brown",
    colorVariation = list(key = "brightness", to = 0.50),
    dataLabels = list(enabled = TRUE,
                      style = list(fontSize = "12px",
                                   textOutline = FALSE, 
                                   color = "white", 
                                   fontWeight = "normal")
    )
  )
  )

pkmn_min <- treemap_data1 %>% 
  select(category,subcategory,name) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "上市时间区间", subcategory))) %>%
  mutate(val = 1)

cols <- pkmn_min %>% 
  count(category,subcategory, sort = TRUE) %>% 
  pull(subcategory) %>% 
  unique()

library(dplyr)

hchart(
  data_to_hierarchical(treemap_data1,c("category","subcategory","name"), size=Volume, 
                       colors =rev(viridis(8))),type = "treemap",allowDrillToNode = TRUE,
  tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "全局作战操盘地图可视化",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "30px", color = "pink", fontWeight = "bold")) %>% 
  hc_size(height = 750,width = 1350)


##########################--------结束############################

#stocks_name<-stocks_names%>%
#  filter(name %in% c())

#china_stocks <- stocks_name %>%
  mutate(
    stock.prices = map(ts_code, 
                       function(.x) get_stock_prices(.x)
    ),
    log.returns  = map(stock.prices, 
                       function(.x) get_log_returns(.x)),
    mean.log.returns = map_dbl(log.returns, ~ mean(.$Log.Returns)),
    sd.log.returns   = map_dbl(log.returns, ~ sd(.$Log.Returns)),
    n.trade.days = map_dbl(stock.prices, nrow)
  )%>%as_tibble()


