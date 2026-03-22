#######################################################################
#
#            
#                  ETF策略分析
#
#######################################################################

#周线级别的数据

## 调整信号

## 进攻信号

## 加速信号

## 震荡信号

## 日,周,月线级别的信号；
W2ETF<-read_excel('//Users//wulixin//Desktop//基金行情M5W2.xlsx',sheet="基金行情")
W2ETF$交易日期<-ymd(W2ETF$交易日期)
W2ETF$`涨跌幅（%）`<-as.numeric(W2ETF$`涨跌幅（%）`)
W2ETF$`成交金额(万元)`<-as.numeric(W2ETF$`成交金额(万元)`)
W2ETF$证券简称<-as.factor(W2ETF$证券简称)
W2ETF$pct_ch<-W2ETF$`涨跌幅（%）`/100
W2ETF$type<-ifelse(W2ETF$pct_ch>0.04 ,"本周有大资金介入",
                     ifelse(W2ETF$pct_ch>0.02 ,"温和看涨",
                            ifelse(W2ETF$pct_ch>-0.01 ,"不看跌",
                                   ifelse(W2ETF$pct_ch>-0.03 ,"温和看跌","本周有大资金流出"))))

W2ETF$周<-week(W2ETF$交易日期)

week(ymd('20240516'))

##涨幅居前的

W2ETF%>%filter(交易日期==ymd('20240510'))%>%arrange(desc(`涨跌幅（%）`))%>%top_n(10)

##跌幅居前的
W2ETF%>%filter(交易日期==ymd('20240510'))%>%arrange(`涨跌幅（%）`)%>%top_n(10)

yesterday1<-str_remove(str_remove(Sys.Date()-1, "-"),"-")
yesterday2<-str_remove(str_remove(Sys.Date()-2, "-"),"-")
yesterday3<-str_remove(str_remove(Sys.Date()-3, "-"),"-")
yesterday4<-str_remove(str_remove(Sys.Date()-4, "-"),"-")

##五天里面三天下跌

## 五天里面四天下跌的

W2ETF$N<-1

###                         信号-----上涨风险标

W2ETF%>%filter(pct_ch>0)%>%group_by(证券简称)%>%select(证券简称,N)%>%count()%>%arrange(desc(n))


###能够找出当周最强的ETF   信号————调整风向标


W2ETF%>%filter(pct_ch< -0.01)%>%group_by(证券简称)%>%select(证券简称,N)%>%count()%>%arrange(desc(n))


###寻找含有特定名字的ETF

library(stringi)
library(stringr)
datatable(W2ETF%>%
  mutate(GaiNian=stri_detect_fixed(证券简称,"算"))%>%
 filter(GaiNian==TRUE))

set_flextable_defaults(
  font.size = 10, theme_fun = theme_vanilla,
  padding = 6,
  background.color = "lightblue")

flextable(W2ETF%>%
            mutate(GaiNian=stri_detect_fixed(证券简称,"算"))%>%
            filter(GaiNian==TRUE & 交易日期==ymd('20240510') ))

library(flextable)
library(htmlTable)
library(dashTable)


head(W2ETF)
W2ETF$交易日期
##涨幅居前的
todaydataETF<-W2ETF%>%
  filter(交易日期==ymd('20240510') & pct_ch>0)%>%arrange(pct_ch)%>%select("证券简称","证券代码","周")

colnames(todaydataETF)<-c("名称","代码","周")
todaydataETF$类型<-"本周热度飙升板"
todaydataETF$名称<-as.character(todaydataETF$名称)
head(todaydataETF)



dataETF<-read_excel('//Users//wulixin//Desktop//基金行情.xlsx',sheet="基金行情")
dataETF$交易日期<-ymd(dataETF$交易日期)
dataETF$`涨跌幅（%）`<-as.numeric(dataETF$`涨跌幅（%）`)
dataETF$`成交金额(万元)`<-as.numeric(dataETF$`成交金额(万元)`)
dataETF$证券简称<-as.factor(dataETF$证券简称)
dataETF$pct_ch<-dataETF$`涨跌幅（%）`/100
dataETF$type<-ifelse(dataETF$pct_ch>0.04 ,"本周有大资金介入",
                     ifelse(dataETF$pct_ch>0.02 ,"温和看涨",
                            ifelse(dataETF$pct_ch>-0.01 ,"不看跌",
                                   ifelse(dataETF$pct_ch>-0.03 ,"温和看跌","本周有大资金流出"))))

dataETF$周<-week(dataETF$交易日期)
#####本周有大资金偏好的
#todaydataETF<-dataETF%>%
#  filter(type=="本周有大资金介入")%>%
#  select("证券简称","证券代码","周")

todaydataETF<-dataETF%>%
  filter(pct_ch>0)%>%
  select("证券简称","证券代码","周")

colnames(todaydataETF)<-c("名称","代码","周")
todaydataETF$类型<-"本周热度飙升板"
todaydataETF$名称<-as.character(todaydataETF$名称)

TJ<-as.data.frame(table(todaydataETF$名称,todaydataETF$类型))
#TJ%>%filter(TJ$Freq>2)
########词云图可视化
library(d3wordcloud)
d3wordcloud(TJ$Var1, TJ$Freq, colors = c("#000000", "#0000FF", "#FF0000"))






library(showtext)
showtext_auto(enable=TRUE)
font_add('Songti','Songti.ttc')
font_families()

stocks_name<-stocks_names%>%
  filter(name %in% c("五粮液","贵州茅台","泸州老窖",
                     "洋河股份"))



start_date<-Sys.Date()-days(365*3)
china_stocks <- stocks_name %>%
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


china_stocksdata<-china_stocks%>%unnest(stock.prices)

china_stocksdata$Close
## Not run: 
# Can also group inside & use .color_var
china_stocksdata %>%
  mutate(year = year(Date)) %>%
  plot_time_series_boxplot(
    Date,Close,
    .period      = "3 months",
    .facet_vars   = c(name, year), # add groups/facets
    .color_var    = year,            # color by year
    .facet_ncol   = 4,
    .facet_scales = "free",
    .interactive  = FALSE)


china_stocksdata %>%
  plot_time_series_boxplot(
    Date, log(Close),
    .period      = "3 months",
    .color_var    = year(Date),
    .facet_vars   = contains("name"),
    .facet_ncol   = 2,
    .facet_scales = "free",
    .y_lab        = "Log Scale",
    .interactive  = FALSE)



library(tidyverse)
library(tidyquant)
library(lubridate)
library(timetk)


# * Save Workbook ----
saveWorkbook(wb, "//Users//wulixin//Desktop//stock_analysis.xlsx", overwrite = TRUE)

# * Open the Workbook ----
openXL("//Users//wulixin//Desktop//stock_analysis.xlsx")

