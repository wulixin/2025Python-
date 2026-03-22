##################################################################################
#
#          2025年 时间，市值，股价维度构建更细化的作战地图
#
#
################################################################################



{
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
  library(Tushare) }




pro_api<-function (token) 
{
  http_url <- "http://api.Tushare.pro"
  return(function(api_name, ...) {
    params <- list(token = token, api_name = api_name, params = list(...))
    r <- httr::POST(http_url, body = params, encode = "json")
    res <- httr::content(r, "parsed", "application/json")
    if (is.null(res$data)) {
      return(NULL)
    }
    columns <- res$data$fields
    items <- res$data$items
    df <- as.data.frame(data.table::rbindlist(items))
    colnames(df) <- columns
    return(df)
  })
}

pro <-pro_api(token ='fe8102bf83f5f83f6608aa46fa5e985c534c227786236a1192e5fd55')


stocks_names<-pro(api_name = 'stock_basic')
#write.csv(stocks_names,'//Users//wulixin//Desktop//stocksnames20250315.csv')

url<-'api.Tushare.pro'

#api <- Tushare::pro_api(token = 'fe8102bf83f5f83f6608aa46fa5e985c534c227786236a1192e5fd55')
#api(api_name = 'stock_basic')


latest_week<-Sys.Date()-days(15)
latest_day<-Sys.Date()-days(1)
latest_week<-Sys.Date()-days(15)
latest_month<-Sys.Date()-days(30)
start_date<-Sys.Date()-days(350)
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


## 获取数据  时间  
dataprices = pro(api_name="daily",trade_date='20250314')
library(dplyr)
library(data.table)
library(readr)
library(readxl)
#stocks_names<-read.csv("//Users//wulixin//Desktop//stocksnames20240112.csv")
stocks_names<-fread("//Users//wulixin//Desktop//stocksnames20250208.csv",drop=1)
#stocks_names<-read.csv("//Users//wulixin//Desktop//最新上市公司数据.csv")
Stocks_ZZ<-read_excel('//Users//wulixin//Desktop//中证股息率与市净率.xls',sheet="个股数据")
Stocks_C<-Stocks_ZZ%>%select("证券名称","一级行业名称","三级行业名称","四级行业名称")            
colnames(Stocks_C)<-c("name","industry_1","industry_3","industry_4")


####2024-5-05 ST股票研究

df_all<-dataprices%>%
  #filter(pct_chg < 21)%>%
  left_join(stocks_names)%>%
  left_join(Stocks_C)

#  加入第三行业，第四行业
df_all<-df_all%>%left_join(Stocks_C)

#####################  第一个维度思考  小盘股空间大，翻倍概率大，大盘成交量高，流动性好！

##大盘低价股意味着稳定，小盘低价股意味着困境，机会，成长；

## 时间维度更加细化，每年，每个季度，每个月；

## 基于上面三个维度的深度思考将产生价值；


df_all$ShiZhi<-cut(df_all$amount,breaks=quantile(df_all$amount),
                   labels=c("迷你盘","小盘股","中盘股","大盘股"))


#######################从近期的资金流向进行切入 统计数据 

cxcount3<-as.data.frame(df_all%>%filter(pct_chg>3)%>%count(industry_3)%>%arrange(desc(n)))
cxcount3$industry_3<-as.factor(cxcount3$industry_3)

cxcount3$n<-as.numeric(cxcount3$n)

cxcount3<-cxcount3%>%filter(n>6)

cxcount4<-as.data.frame(df_all%>%filter(pct_chg>3)%>%count(ShiZhi))
cxcount4$pecent<-(cxcount4$n/sum(cxcount4$n))

highchart() %>% 
  hc_add_series(cxcount3, "column",
                hcaes(x = industry_3,y = n), name = "主力流入细分行业") %>%
  hc_add_series(cxcount4,"pie",
                hcaes(name = ShiZhi,y = pecent), name = "资金偏好公司特征") %>%
  # Options for each type of series
  hc_plotOptions(
    series = list(showInLegend = TRUE,pointFormat = "{point.y}",colorByPoint = TRUE),
    pie = list(center = c('70%', '25%'),size = 200,dataLabels = list(enabled = TRUE) )  ) %>%
  # Axis
  hc_yAxis(title = list(text = "涨幅超过3%的公司数量"),labels = list(format = "{value}") ) %>% 
  hc_xAxis( categories = cxcount3$industry_3) %>%
  hc_plotOptions(series = list(boderWidth = 0,dataLabels = list(enabled = TRUE))) %>%
  # Titles, subtitle, caption and credits
  hc_title(text = "羊群战略——板块维度+中小盘维度") %>% 
  hc_subtitle(text =  "发现羊群最新动态,把握群体共性与个体差异性") %>%
  hc_caption(text = "行为金融学派</br>武利鑫————首战即决战，一战定乾坤，专注于为大资金干大战定天下") %>% 
  hc_credits(enabled = TRUE, text = "来自QuandlChina",
             href = "https://wulixin.github.io//QuandlFinance//home.html",style = list(fontSize = "12px") ) %>% 
  hc_size( height = 600)%>%
  hc_add_theme(hc_theme_sandsignika())

######################################细分到第四级行业

df_all$ShiZhi<-cut(df_all$amount,breaks=quantile(df_all$amount),
                   labels=c("迷你盘","小盘股","中盘股","大盘股"))
### 统计数据    可以使用的第一个大图   

cxcount3<-as.data.frame(df_all%>%filter(pct_chg>3)%>%count(industry_4)%>%arrange(desc(n)))
cxcount3$industry_4<-as.factor(cxcount3$industry_4)

cxcount3$n<-as.numeric(cxcount3$n)

cxcount3<-cxcount3%>%filter(n>6)

cxcount4<-as.data.frame(df_all%>%filter(pct_chg>3)%>%count(ShiZhi))
cxcount4$pecent<-(cxcount4$n/sum(cxcount4$n))


### 细分到更加细分的行业赛道维度

highchart() %>% 
  hc_add_series(cxcount3, "column",
                hcaes(x = industry_4,y = n), name = "主力流入细分行业") %>%
  hc_add_series(cxcount4,"pie",
                hcaes(name = ShiZhi,y = pecent), name = "资金偏好公司特征") %>%
  # Options for each type of series
  hc_plotOptions(
    series = list(showInLegend = TRUE,pointFormat = "{point.y}",colorByPoint = TRUE),
    pie = list(center = c('70%', '25%'),size = 200,dataLabels = list(enabled = TRUE) )  ) %>%
  # Axis
  hc_yAxis(title = list(text = "涨幅超过3%的公司数量"),labels = list(format = "{value}") ) %>% 
  hc_xAxis( categories = cxcount3$industry_4) %>%
  hc_plotOptions(series = list(boderWidth = 0,dataLabels = list(enabled = TRUE))) %>%
  # Titles, subtitle, caption and credits
  hc_title(text = "羊群战略——板块维度+中小盘维度") %>% 
  hc_subtitle(text =  "发现羊群最新动态,把握群体共性与个体差异性") %>%
  hc_caption(text = "行为金融学</br>武利鑫————首战即决战，一战定乾坤，专注于为大资金干大战定天下") %>% 
  hc_credits(enabled = TRUE, text = "来自QuandlChina",
             href = "https://wulixin.github.io//QuandlFinance//home.html",style = list(fontSize = "12px") ) %>% 
  hc_size( height = 600)%>%
  hc_add_theme(hc_theme_sandsignika())

##########################发现感兴趣的细分四级行业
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


library(viridis)
library(viridisLite)
library(janitor)
library(lares)
library(lubridate)
#时间变量的生成
df_all$list_date<-ymd(df_all$list_date)
df_all$year<-year(df_all$list_date)
df_all$mon<-as.factor(paste('上市月份',month(df_all$list_date),seq=''))



####### 上市时间分组  年+月分组  

df_all$Time<-as.numeric(today()-df_all$list_date)

df_all$Timegroup = as.factor(paste('上市时间区间',cut(df_all$Time, c(0, 15, 75, 300,700)),seq=''))


####################具体到某一年，12个月，特定行业赛道的上市公司

unique(cxcount3$industry_4)


treemap_data1 <- df_all%>%
  filter(year == 2022)%>%
  filter(industry_4 %in% unique(cxcount3$industry_4))%>%
  mutate(category = gsub(" ", "-",industry_4),
         subcategory = gsub(" ", "-",mon),
         ratio=as.numeric(pct_chg),
         Volume=as.numeric(vol)) %>%
  select(category, subcategory,name,Volume,ratio)


pkmn_min <- treemap_data1 %>% 
  select(category,subcategory,name) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "上市时间区间", subcategory))) %>%
  mutate(val = 1)

cols <- pkmn_min %>% 
  count(category,subcategory, sort = TRUE) %>% 
  pull(subcategory) %>% 
  unique()

#######图形一：全局操盘视图  热门行业-特定年--特定市值大小

library(dplyr)

hchart(
  data_to_hierarchical(treemap_data1,c("category","subcategory","name"), size=Volume, 
                       colors =rev(viridis(8))),type = "treemap",allowDrillToNode = TRUE,
  tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "全局作战操盘地图————最新资金流向2022年上市的细分赛道公司",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "40px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 750,width = 1350) 



#######   加入市值维度，小市值高风险高收益

df_all$ShiZhi<-cut(df_all$amount,breaks=quantile(df_all$amount),
                   labels=c("迷你盘","小盘股","中盘股","大盘股"))


treemap_data2 <- df_all%>%
  filter(year == 2021)%>%
  filter(industry_4 %in% unique(cxcount3$industry_4))%>%
  mutate(category = gsub(" ", "-",industry_4),
         subcategory1 = gsub(" ", "-",ShiZhi),
         subcategory = gsub(" ", "-",mon),
         ratio=as.numeric(pct_chg),
         Volume=as.numeric(vol)) %>%
  select(category,subcategory1,subcategory,name,Volume,ratio)



pkmn_min <- treemap_data2 %>% 
  select(category,subcategory1,subcategory,name) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory1= ifelse(is.na(subcategory), category, paste(category, "市值规模", subcategory1,subcategory))) %>%
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category,subcategory1,"上市时间区间", subcategory)))%>%
  mutate(val = 1)

hchart(
  data_to_hierarchical(treemap_data2,c("category","subcategory1","subcategory","name"), size=ratio, 
                       colors =rev(viridis(8))),type = "treemap",allowDrillToNode = TRUE,
  tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "全局多层次细分作战图——资金重点流入行业,赛道,2021年内上市的公司,风格",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "40px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 750,width = 1350)



###########################区域经济产业链特色研究  特定区域 国企，民企，央企
# 地理维度——区域经济产业链特色

unique(df_all$act_ent_type)


treemap_data4 <- df_all%>%
  filter(area=="上海")%>%
  filter(act_ent_type %in% c('NA','无','地方国企','民营企业','中央企业','外资企业','集体企业','校办企业'))%>%
  mutate(category = gsub(" ", "-",act_ent_type),
         subcategory = gsub(" ", "-",industry_4),
         ratio=as.numeric(pct_chg),
         Volume=as.numeric(vol)) %>%
  select(category, subcategory,name,Volume,ratio)

pkmn_min <- treemap_data4 %>% 
  select(category,subcategory,name) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "行业", subcategory))) %>%
  mutate(val = 1)


hchart(
  data_to_hierarchical(treemap_data4,c("category","subcategory","name"), 
                       size=Volume, colors =rev(viridis(12))),type = "treemap",
  allowDrillToNode = TRUE,tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "全局多层次细分作战图——上海,央企国企分布,行业,产业链,上下游",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "40px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 750,width = 1350)



#################################最近5年上市的注册制新公司


treemap_data4 <- df_all%>%
  filter(area=="上海")%>%
  filter(year>2019)%>%
  mutate(category = gsub(" ", "-",market),
         subcategory = gsub(" ", "-",industry_4),
         ratio=as.numeric(pct_chg),
         Volume=as.numeric(vol)) %>%
  select(category, subcategory,name,Volume,ratio)

pkmn_min <- treemap_data4 %>% 
  select(category,subcategory,name) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "行业", subcategory))) %>%
  mutate(val = 1)


hchart(
  data_to_hierarchical(treemap_data4,c("category","subcategory","name"), 
                       size=Volume, colors =rev(viridis(12))),type = "treemap",
  allowDrillToNode = TRUE,tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "全局多层次细分作战图——上海2019年注册制以来上市公司,行业分布",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "40px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 750,width = 1350)



##########################################某个特定的感兴趣的细分行业
treemap_data4 <- df_all%>%
  filter(industry=="黄金")%>%
  mutate(category = gsub(" ", "-",industry_4),
         subcategory = gsub(" ", "-",area),
         ratio=as.numeric(pct_chg),
         Volume=as.numeric(vol)) %>%
  select(category, subcategory,name,Volume,ratio)


pkmn_min <- treemap_data4 %>% 
  select(category,subcategory,name) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "行业", subcategory))) %>%
  mutate(val = 1)

################增加新的背景
hchart(
  data_to_hierarchical(treemap_data4,c("category","subcategory","name"), 
                       size=Volume, colors = rev(viridis(12))),type = "treemap",
  allowDrillToNode = TRUE,tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "全局多层次细分作战图——家有金矿",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "40px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 950,width = 1580)%>%
  #hc_add_theme(hc_theme_ft())
  #hc_add_theme(hc_theme_tufte2())
  hc_add_theme(hc_theme_sandsignika())


############时间维度 年、月 

df_all$industry_3

df_allJX <- df_all%>%
  #filter(industry_4 %in% cxcount3$industry_4)%>%
  #filter(industry_3=="交通基本设施")%>%
  filter(ymd(list_date)>ymd("19910601"))


library(lubridate)
treemap_data3 <- df_all%>%
  #filter(industry_4 %in% cxcount3$industry_4)%>%
  filter(industry=="黄金")%>%
  mutate(category = gsub("上市", "-", year),
         subcategory = gsub("上市", "-",mon),
         ratio=as.numeric(pct_chg),
         Volume=as.numeric(vol)) %>%
  select(category, subcategory,name,Volume,ratio)


pkmn_min <- treemap_data3 %>% 
  select(category,subcategory,name) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "上市月份", subcategory))) %>%
  mutate(val = 1)

hchart(
  data_to_hierarchical(treemap_data3,c("category","subcategory","name"), 
                       size=Volume, colors =rev(viridis(12))),type = "treemap",
  allowDrillToNode = TRUE,tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "全局多层次细分作战图——次新|小盘",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "40px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 950,width = 1850)%>%
  hc_add_theme(hc_theme_ffx())


######################################################################
#
#
#                      次新股缩量图形
#
######################################################################

library(flexpivot)
library(flextable)
library(janitor)
library(purrr)
df_all %>%
  tabyl(industry_4)%>%
  adorn_totals("row") %>%
  adorn_pct_formatting()%>%
  arrange(desc(n))%>%
  filter(n>6)%>%
  knitr::kable()

#########################针对某个具体板块的缩量放量分析
library(dplyr)
library(highcharter)
library(purrr)
library(tidyr)
library(tidyverse)
library(dplyr)
library(purrr)

#,"铅锌","黄金"
stocks_name<-df_all%>%
  filter(industry_4 %in% cxcount3$industry_4)

china_stocks <- stocks_name%>%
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

china_stocksdata<-china_stocks%>%
  unnest(stock.prices)%>%
  mutate(Time=as.numeric(today()-ymd(list_date)))

#########################################游资偏好于爆发力排名

NEWD<-china_stocksdata%>%group_by(name)%>%
  mutate(return=(Close-Open)/Open)%>%
  ungroup(name)

NEWD$return_type<-cut(NEWD$return, breaks=c(-0.1,-0.05,-0.015,0,0.03,0.06,0.08,0.12), 
                      labels =c("大跌","中跌","微跌","小涨","中涨","爆发力","游资偏好"))


library(janitor)
library(lares)
library(DT)
library(stringi)
library(stringr)
COUNTC<-NEWD%>%
  filter(Date>ymd(Sys.Date()-300))%>%
  select(name,return_type)%>%left_join(df_all%>%select(name,ShiZhi,Timegroup))


COUNTC %>%
  tabyl(name, return_type)%>%
  select(name,爆发力,游资偏好)%>%
  arrange(desc(游资偏好))%>%
  datatable()
#########################################################################################

fntltp <- JS("function(){
  return this.point.x + ' ' +  this.series.yAxis.categories[this.point.y] + ': ' +
  Highcharts.numberFormat(this.point.value, 2);
}")

plotline <- list(
  color = "#fde725", value = 1963, width = 4, zIndex = 5,
  label = list(
    text = "Vaccine Intoduced", verticalAlign = "top",
    style = list(color = "#606060"), textAlign = "left",
    rotation = 0, y = -5
  )
)

hchart(
  china_stocksdata%>%filter(Date>ymd('20220101')), 
  "heatmap", hcaes(x =Date,y = name, value = Volume) ) %>%
  hc_colorAxis(
    stops = color_stops(10, viridisLite::inferno(10, direction = -1)),type = "logarithmic") %>%
  hc_yAxis(title = list(text = ""),reversed = TRUE, offset = -20,tickLength = 0,
           gridLineWidth = 0, minorGridLineWidth = 0,labels = list(style = list(fontSize = "15px"))) %>%
  hc_tooltip(formatter = fntltp) %>%
  hc_xAxis( plotLines = list(plotline)) %>%
  hc_title(text = "黄金坑战法监测系统") %>%
  hc_subtitle( text = "首战即决战，一战定乾坤，干大战定天下——LiXin Wu") %>% 
  hc_legend(layout = "horizontal", verticalAlign = "top", align = "left",valueDecimals = 0) %>%
  hc_size(height = 750,width = 1350)



