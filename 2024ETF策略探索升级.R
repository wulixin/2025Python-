####################################################################################
#
#
#                     ETF策略可视化分析
#
####################################################################################
library(readr)
library(readxl)
library(lubridate)
library(dplyr)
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

##今日涨幅居前的
todaydataETF<-dataETF%>%
  filter(交易日期== ymd('20241018') & pct_ch>0.01)%>%
  arrange(desc(pct_ch))

hchart(todaydataETF,type="column",hcaes(x='证券简称',y= 'pct_ch'),
       ptions3d = list(enabled = TRUE, beta = 20, alpha = 15))%>%
  hc_subtitle(text = "今日涨幅排行榜",align = "center",style = list(color = "#2b908f", fontWeight = "bold",fontSize='20PX'))%>%
  hc_legend(enabled = TRUE) %>%
  hc_plotOptions(series = list( boderWidth = 0.2,dataLabels = list(enabled = TRUE)))%>%
  hc_add_theme(hc_theme_darkunica())%>%
  hc_labels(items = list(list(html = "<p>QuandlFinance <b>lixin wu</b><br></p>",
         style = list(left = "150%",top = "150%" )) ) )%>%
  hc_rangeSelector(verticalAlign = "bottom",selected = 4)

head(todaydataETF)

##连续两个交易日涨幅大于0   这个数据可能为0 
LastdaydataETF<-dataETF%>%
  filter(交易日期== ymd('20241017') & pct_ch>0.01)%>%
  arrange(desc(pct_ch))

hchart(LastdaydataETF,type="column",hcaes(x='证券简称',y= 'pct_ch'),
       ptions3d = list(enabled = TRUE, beta = 20, alpha = 15))%>%
  hc_subtitle(text = "昨日涨幅排行榜",align = "center",style = list(color = "#2b908f", fontWeight = "bold",fontSize='20PX'))%>%
  hc_legend(enabled = TRUE) %>%
  hc_plotOptions(series = list( boderWidth = 0.2,dataLabels = list(enabled = TRUE)))%>%
  hc_add_theme(hc_theme_darkunica())%>%
  hc_labels(items = list(list(html = "<p>QuandlFinance <b>lixin wu</b><br></p>",
                              style = list(left = "150%",top = "150%" )) ) )%>%
  hc_rangeSelector(verticalAlign = "bottom",selected = 4)



##本周有大资金偏好的
#todaydataETF<-dataETF%>%
#  filter(type=="本周有大资金介入")%>%
#  select("证券简称","证券代码","周")

###############################周排名表与词云图
todaydataETF<-dataETF%>%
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





## 波动率指标的生成

################################## 高开分析



GK_dataETF<-dataETF%>%
  filter(交易日期== ymd('20241018') & pct_ch>0.01)%>%
  filter(高开=='高开')%>%
  arrange(desc(pct_ch))

hchart(GK_dataETF,type="column",hcaes(x='证券简称',y= 'pct_ch'),
       ptions3d = list(enabled = TRUE, beta = 20, alpha = 15))%>%
  hc_subtitle(text = "今日高开排行榜",align = "center",style = list(color = "#2b908f", fontWeight = "bold",fontSize='20PX'))%>%
  hc_legend(enabled = TRUE) %>%
  hc_plotOptions(series = list( boderWidth = 0.2,dataLabels = list(enabled = TRUE)))%>%
  hc_add_theme(hc_theme_darkunica())%>%
  hc_labels(items = list(list(html = "<p>QuandlFinance <b>lixin wu</b><br></p>",
                              style = list(left = "150%",top = "150%" )) ) )%>%
  hc_rangeSelector(verticalAlign = "bottom",selected = 4)

############################# 低价
library(skimr)
skim(dataETF$今收)

Low_dataETF<-dataETF%>%
  filter(交易日期== ymd('20241018') & pct_ch>0.04)%>%
  filter(今收<0.628)%>%
  arrange(desc(今收))

hchart(Low_dataETF,type="column",hcaes(x='证券简称',y= '今收'),
       ptions3d = list(enabled = TRUE, beta = 20, alpha = 15))%>%
  hc_subtitle(text = "低估超跌ETF研究",align = "center",style = list(color = "#2b908f", fontWeight = "bold",fontSize='20PX'))%>%
  hc_legend(enabled = TRUE) %>%
  hc_plotOptions(series = list( boderWidth = 0.2,dataLabels = list(enabled = TRUE)))%>%
  hc_add_theme(hc_theme_darkunica())%>%
  hc_labels(items = list(list(html = "<p>QuandlFinance <b>lixin wu</b><br></p>",
                              style = list(left = "150%",top = "150%" )) ) )%>%
  hc_rangeSelector(verticalAlign = "bottom",selected = 4)


######################### 高价

High_dataETF<-dataETF%>%
  filter(交易日期== ymd('20241018') & pct_ch>0.04)%>%
  filter(今收>1.31)%>%
  arrange(desc(今收))

hchart(High_dataETF,type="column",hcaes(x='证券简称',y= '今收'),
       ptions3d = list(enabled = TRUE, beta = 20, alpha = 15))%>%
  hc_subtitle(text = "高价长期遗传高胜率ETF研究",align = "center",style = list(color = "#2b908f", fontWeight = "bold",fontSize='20PX'))%>%
  hc_legend(enabled = TRUE) %>%
  hc_plotOptions(series = list( boderWidth = 0.2,dataLabels = list(enabled = TRUE)))%>%
  #hc_add_theme(hc_theme_darkunica())%>%
  hc_add_theme(hc_theme_economist())%>%
  hc_labels(items = list(list(html = "<p>QuandlFinance <b>lixin wu</b><br></p>",
                              style = list(left = "150%",top = "150%" )) ) )%>%
  hc_rangeSelector(verticalAlign = "bottom",selected = 4)


##################指数择时,风格配置,行业配置
  
### 大消费,大健康,大金融,新科技,新能源,新基建,国产替代；
### 房地产产业链,电子商务产业链,智能汽车产业链,特高压产业链,军工产业链,实体经济产业链；
###能源安全,粮食安全,民生安全,交通强国,化工强国,文化强国,制造业强国,金融强国,科技强国；
###西南(云贵川),西北(宁甘青新藏),东北(辽吉黑),东南,中部,

ETF_Stra<-read_excel('//Users//wulixin//Desktop//ETF纵横资本.xlsx',sheet="ETF策略")
 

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

library(lubridate)

ETF_ALL$`成交量（万份）`

treemap_data4 <- ETF_ALL%>%
  filter(交易日期==ymd('20241028'))%>%
  mutate(category = gsub(" ", "-",Type),
         subcategory = gsub(" ", "-",type),
         ratio=as.numeric(pct_ch),
         Volume=as.numeric(今收)) %>%
  select(category,subcategory,证券简称,Volume,ratio)

pkmn_min <- treemap_data4 %>% 
  select(category,subcategory,证券简称) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "行业", subcategory))) %>%
  mutate(val = 1)


hchart(
  data_to_hierarchical(treemap_data4,c("category","subcategory","证券简称"), 
                       size=Volume, colors = rev(viridis(4))),type = "treemap",
  allowDrillToNode = TRUE,tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "ETF作战策略全景视图",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "50px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 950,width = 1580)%>%
  #hc_add_theme(hc_theme_sandsignika())
  #hc_add_theme(hc_theme_darkunica())
  hc_add_theme(hc_theme_ffx())
  #hc_add_theme(hc_theme_google())
#hc_add_theme(hc_theme_tufte2())
#hc_add_theme(hc_theme_monokai())
#hc_add_theme(hc_theme_ft())
#hc_add_theme(hc_theme_darkunica())
#hc_add_theme(hc_theme_sparkline())

'#101010'

unique(ETF_ALL$Type)

treemap_data3 <- ETF_ALL%>%
  filter(交易日期==ymd('20241018'))%>%
  filter(!Type  %in%c("LOF策略","REIT","债券投资","定开产品"))%>%
  mutate(category = gsub(" ", "-",Type),
         subcategory = gsub(" ", "-",type),
         ratio=as.numeric(pct_ch),
         Volume=as.numeric(今收)) %>%
  select(category,subcategory,证券简称,Volume,ratio)

pkmn_min <- treemap_data3 %>% 
  select(category,subcategory,证券简称) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "行业", subcategory))) %>%
  mutate(val = 1)


hchart(
  data_to_hierarchical(treemap_data3,c("category","subcategory","证券简称"), 
                       size=Volume, colors = rev(viridis(4))),type = "treemap",
  allowDrillToNode = TRUE,tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "ETF作战策略全景视图",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "50px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 950,width = 1580)%>%
  hc_add_theme(hc_theme_sandsignika())
  
  
  
1 买入持有策略：长期持有；
2 买入持有策略：定投策略；
3 轮动投资策略：指数择时；
4 轮动投资策略：风格配置；
5 轮动投资策略：行业配置；
6 ETF期现联动策略；
  保险策略：持有现货+买入认沽；
  备兑开仓策略：持有现货+卖出认购；
  领口期权策略：持有现货+买入认沽+卖出认购；
7 ETF的网格交易策略；
8 组合投资策略：大类资产；
9 组合投资策略：核心卫星；




