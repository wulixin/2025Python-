--------------------------------------------------------------------------------------
  
  
 "ETF智能大投研系统——————全面覆盖|专业专注|高效运作,投资有风险,沟通最重要 "


---------------------------------------------------------------------------------------
library(dplyr)
library(flexdashboard)
library(ggrepel)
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
library(tvthemes)
library(dygraphs)
library(ggplot2) 
library(plotly)
library(highcharter)
library(ggvis)
library(ggmap)
#other packages
library(dplyr)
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
library(Quandl)
library(quantmod)
library(PerformanceAnalytics)
library(foreach)
library(xts)
library(TTR)
library(data.table)
library(dplyr)
library(Tushare)
library(tidyverse)
library(forcats)
library(MAPA)
library(magick)
library(nnfor)
library(astsa)
library(flexdashboard)
#plot packages 
library(dygraphs)
library(ggplot2)
library(plotly)
library(highcharter)
library(ggvis)
library(ggmap)
#finance packages 
library(readr)
library(devtools)
library(lubridate)
library(billboarder)
library(wordcloud2)
library(jiebaR)
library(tmcn)
library(gplots)
library(RColorBrewer)
library(heatmaply)
#library(d3heatmap)
library(quantmod)
library(shiny)
library(shinyWidgets)
library(bs4Dash)
library(plotly)
library(shiny)
#library(fontawesome)
library(DT)
library(shinydashboard)
library(leaflet)
library(dygraphs)
library(visNetwork)
library(treemap)
library(viridis)
library(RColorBrewer)
library(highcharter)
library(ggplot2)
library(echarts4r)
library(ECharts2Shiny)
library(data.table)
library(dplyr)
library(jsonlite)
library(Tushare)
library(xts)

###日期参数设置
today<-ymd(Sys.Date())
today<-str_remove(str_remove(Sys.Date(), "-"),"-")
latest_month<-str_remove(str_remove(Sys.Date()-150, "-"),"-")
start_date<-Sys.Date()-years(1)


pro_api<-function (token) {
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
  }) }


pro <-pro_api(token ='fe8102bf83f5f83f6608aa46fa5e985c534c227786236a1192e5fd55')
#
#stocks_names<-pro(api_name = 'stock_basic')

#stocks_names<-pro(api_name='stock_basic',fields='ts_code,symbol,name,area,industry,list_date')

#
stocks_names<-read_csv('//Users//wulixin//Desktop//stocksnames20250826.csv')
#stocks_names<-read_csv('//Users//wulixin//Desktop//最新202411上市公司数据.csv')

library(dplyr)
library(tidyverse)
library(tidyr)
library(readxl)
library(readr)
library(lubridate)
dataETF<-read_excel('//Users//wulixin//Desktop//基金行情.xlsx',sheet="基金行情")
dataETF$交易日期<-ymd(dataETF$交易日期)
dataETF$`涨跌幅（%）`<-as.numeric(dataETF$`涨跌幅（%）`)
dataETF$`成交金额(万元)`<-as.numeric(dataETF$`成交金额(万元)`)
dataETF$证券简称<-as.factor(dataETF$证券简称)
dataETF$前收<-as.numeric(dataETF$前收)
dataETF$开盘<-as.numeric(dataETF$开盘)
dataETF$最高<-as.numeric(dataETF$最高)
dataETF$最低<-as.numeric(dataETF$最低)
dataETF$今收<-as.numeric(dataETF$今收)
dataETF$高开<-ifelse((dataETF$开盘-dataETF$前收)>0,'高开','低开')
dataETF$pct_ch<-dataETF$`涨跌幅（%）`/100
dataETF$type<-ifelse(dataETF$pct_ch>0.04 ,"本周有大资金介入",
                     ifelse(dataETF$pct_ch>0.02 ,"温和看涨",
                            ifelse(dataETF$pct_ch>-0.01 ,"不看跌",
                                   ifelse(dataETF$pct_ch>-0.03 ,"温和看跌","本周有大资金流出"))))
dataETF$周<-week(dataETF$交易日期)
dataETF$星期几<-wday(dataETF$交易日期)
dataETF$星期<-case_when(dataETF$星期几== 1 ~ '星期一',
                      dataETF$星期几== 2 ~ '星期二',
                      dataETF$星期几== 3 ~ '星期三',
                      dataETF$星期几== 4 ~ '星期四',
                      dataETF$星期几== 5 ~ '星期五',
                      dataETF$星期几== 6 ~ '星期六',
                      dataETF$星期几== 7 ~ '星期日')

ETF_Stra<-read_excel('//Users//wulixin//Desktop//ETF未来产业标签.xlsx',sheet="ETF策略")

### ETF作战全局视图

ETF_ALL<-dataETF%>%left_join(ETF_Stra)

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
        fontSize = "25px", 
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
                      style = list(fontSize = "19px",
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
                      style = list(fontSize = "18px",
                                   textOutline = FALSE, 
                                   color = "white", 
                                   fontWeight = "normal")
    )
  )
)

treemap_data3 <- ETF_ALL%>%
  filter(交易日期== ymd('20250829'))%>%
  filter(! Type == 'NA')%>%
  mutate(category = gsub(" ", "-",Type),
         subcategory = gsub(" ", "-",Type1),
         subcategory1 = gsub(" ", "-",type),
         ratio=as.numeric(pct_ch),
         Volume=as.numeric(今收)) %>%
  select(category,subcategory,subcategory1,证券简称,Volume,ratio)

pkmn_min <- treemap_data3 %>% 
  select(category,subcategory,subcategory1,证券简称) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "行业", subcategory))) %>%
  mutate(subcategory1= ifelse(is.na(subcategory1), category, paste(subcategory, "信号", subcategory1))) %>%
  mutate(val = 1)


hchart(
  data_to_hierarchical(treemap_data3,c("category","subcategory","subcategory1","证券简称"), 
                       size=Volume, colors = rev(viridis(4))),type = "treemap",
  allowDrillToNode = TRUE,tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "费雪时代聚焦成长❤️ETF作战策略全景视图",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "40px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 950,width = 1780)%>%
  hc_add_theme(hc_theme_sandsignika())


### 今日涨幅排行榜

yesterday1<-str_remove(str_remove(Sys.Date()-1, "-"),"-")
todaydataETF<-ETF_ALL%>%
  filter(交易日期== ymd('20250829') & pct_ch > 0)%>%
  #filter(交易日期== Sys.Date() & pct_ch > 0)%>%
  filter(! Type == 'NA')%>%
  arrange(desc(pct_ch))


hchart(todaydataETF,type="column",hcaes(x='证券简称',y= 'pct_ch'),
       ptions3d = list(enabled = TRUE, beta = 20, alpha = 15))%>%
  hc_subtitle(text = "今日涨幅排行榜",align = "center",style = list(color = "#2b908f", fontWeight = "bold",fontSize='20PX'))%>%
  hc_legend(enabled = TRUE) %>%
  hc_plotOptions(series = list( boderWidth = 0.2,dataLabels = list(enabled = TRUE)))%>%
  hc_labels(items = list(list(html = "<p>QuandlFinance <b>lixin wu</b><br></p>",
                              style = list(left = "150%",top = "150%" )) ) )%>%
  hc_rangeSelector(verticalAlign = "bottom",selected = 4)%>%
  hc_add_theme(hc_theme_sandsignika())



### 高开ETF排行榜


GK_dataETF<-ETF_ALL%>%
  #filter(交易日期== Sys.Date() & pct_ch>0.01)%>%
  filter(交易日期== ymd('20250829') & pct_ch>0.01)%>%
  filter(! Type == 'NA')%>%
  filter(高开=='高开')%>%
  arrange(desc(pct_ch))

hchart(GK_dataETF,type="column",hcaes(x='证券简称',y= 'pct_ch'),
       ptions3d = list(enabled = TRUE, beta = 20, alpha = 15))%>%
  hc_subtitle(text = "今日高开排行榜",align = "center",style = list(color = "#2b908f", fontWeight = "bold",fontSize='20PX'))%>%
  hc_legend(enabled = TRUE) %>%
  hc_plotOptions(series = list( boderWidth = 0.2,dataLabels = list(enabled = TRUE)))%>%
  hc_labels(items = list(list(html = "<p>QuandlFinance <b>lixin wu</b><br></p>",
                              style = list(left = "150%",top = "150%" )) ) )%>%
  hc_rangeSelector(verticalAlign = "bottom",selected = 4)%>%
  hc_add_theme(hc_theme_monokai())



### 高净值ETF趋势挖掘

High_dataETF<-ETF_ALL%>%
  #filter(交易日期== Sys.Date() & pct_ch>0.01)%>%
  filter(交易日期== ymd('20250829') & pct_ch>0.01)%>%
  filter(! Type == 'NA')%>%
  filter(今收>1.31)%>%
  arrange(desc(今收))

hchart(High_dataETF,type="column",hcaes(x='证券简称',y= '今收'),
       ptions3d = list(enabled = TRUE, beta = 20, alpha = 15))%>%
  hc_subtitle(text = "高价长期遗传高胜率ETF研究",align = "center",style = list(color = "#2b908f", fontWeight = "bold",fontSize='20PX'))%>%
  hc_legend(enabled = TRUE) %>%
  hc_plotOptions(series = list( boderWidth = 0.2,dataLabels = list(enabled = TRUE)))%>%
  hc_labels(items = list(list(html = "<p>QuandlFinance <b>lixin wu</b><br></p>",
                              style = list(left = "150%",top = "150%" )) ) )%>%
  hc_rangeSelector(verticalAlign = "bottom",selected = 4) %>%
  hc_add_theme(hc_theme_economist())


### 低价ETF套利机会挖掘

##这个位置有时候会没有数据
Low_dataETF<-ETF_ALL%>%
  #filter(交易日期== Sys.Date() & pct_ch>-0.05)%>%
  filter(交易日期== ymd('20250829') & pct_ch>-0.05)%>%
  filter(! Type == 'NA')%>%
  filter(今收<0.828)%>%
  arrange(desc(今收))

hchart(Low_dataETF,type="column",hcaes(x='证券简称',y= '今收'),
       ptions3d = list(enabled = TRUE, beta = 20, alpha = 15))%>%
  hc_subtitle(text = "低估超跌ETF研究",align = "center",style = list(color = "#2b908f", fontWeight = "bold",fontSize='20PX'))%>%
  hc_legend(enabled = TRUE) %>%
  hc_plotOptions(series = list( boderWidth = 0.2,dataLabels = list(enabled = TRUE)))%>%
  hc_labels(items = list(list(html = "<p>QuandlFinance <b>lixin wu</b><br></p>",
                              style = list(left = "150%",top = "150%" )) ) )%>%
  hc_rangeSelector(verticalAlign = "bottom",selected = 4)%>%
  hc_add_theme(hc_theme_ft())



### 多头走势词云图


todaydataETF<-ETF_ALL%>%
  filter(! Type == 'NA')%>%
  filter(pct_ch>0.001)%>%
  select("证券简称","证券代码","周")

colnames(todaydataETF)<-c("名称","代码","周")
todaydataETF$类型<-"本周热度飙升板"
todaydataETF$名称<-as.character(todaydataETF$名称)

TJ<-as.data.frame(table(todaydataETF$名称,todaydataETF$类型))
#
TJ_ZB<-TJ%>%filter(TJ$Freq>2)%>%arrange(desc(Freq))

########词云图可视化
library(d3wordcloud)
d3wordcloud(TJ$Var1, TJ$Freq, colors = c("#000000", "#0000FF", "#FF0000"))



### LOF基金溢价陷阱

LOF_dataETF<-ETF_ALL%>%
  filter(! Type == 'NA')%>%
  mutate(bdx=最高-最低)%>%
  filter(bdx>0.05)


hchart(LOF_dataETF,type="column",hcaes(x='证券简称',y= 'bdx'),
       ptions3d = list(enabled = TRUE, beta = 20, alpha = 15))%>%
  hc_subtitle(text = "量化溢价陷阱策略",align = "center",style = list(color = "#2b908f", fontWeight = "bold",fontSize='20PX'))%>%
  hc_legend(enabled = TRUE) %>%
  hc_plotOptions(series = list( boderWidth = 0.2,dataLabels = list(enabled = TRUE)))%>%
  hc_labels(items = list(list(html = "<p>QuandlFinance <b>lixin wu</b><br></p>",
                              style = list(left = "150%",top = "150%" )) ) )%>%
  hc_rangeSelector(verticalAlign = "bottom",selected = 4)%>%
  hc_add_theme(hc_theme_monokai())


### LOF量化参与深度

LOF_COUNT<-data.frame(table(LOF_dataETF$证券简称))
library("d3wordcloud")
d3wordcloud(LOF_COUNT$Var1,LOF_COUNT$Freq, size.scale = "linear")


datatable(todaydataETF)

datatable(TJ_ZB)

