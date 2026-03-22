#=========================================================================
#
#                             2025年短线操盘标签系统葵花宝典
#
#===============================================================================

#===============================================================================
#  六大重要方向  大金融，大消费，高科技，新能源，新科技，新基建(数字中国,智慧城市)；
#  房地产产业链，电子商务产业链，手机产业链，汽车产业链，军工产业链；
#能源产业链，粮食产业链，文化产业链；
#  霸王，诸侯王，君王； 鱼肉，鱼头，鱼尾；
#================================================================================


{library(showtext)
  showtext_auto(enable=TRUE)
  font_add('Songti','Songti.ttc')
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
  
  library(highcharter)
  library(purrr)
  library(tidyr)
  library(tidyverse)
  library(dplyr)
  library(janitor)
  library(lares)
  library(DT)
  library(stringi)
  library(stringr)
  
  today<-str_remove(str_remove(Sys.Date(), "-"),"-")}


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


dataprices = pro(api_name="daily",trade_date='20260313')

#stocks_names<-pro(api_name = 'stock_basic')
stocks_names<-read_csv('//Users//wulixin//Downloads//stocksnames20260306.csv')
#write.csv(stocks_names,"//Users//wulixin//Downloads//stocksnames20260213.csv")

library(readxl)
Stocks_ZZ<-read_excel('/Users/wulixin/Downloads/csi20260313.xls',sheet="个股数据")
head(Stocks_ZZ)
Stocks_C<-Stocks_ZZ%>%select("证券名称","一级行业名称","三级行业名称","四级行业名称")            
colnames(Stocks_C)<-c("name","industry_1","industry_3","industry_4")

stocks_names$name<-as.character(stocks_names$name)
Stocks_C
#      2024-5-05 ST股票研究

df_all<-dataprices%>%
  left_join(stocks_names)%>%
  left_join(Stocks_C)


df_all$ShiZhi<-cut(df_all$amount,breaks=quantile(df_all$amount),
                   labels=c("迷你盘","小盘股","中盘股","大盘股"))

df_all$NTpye1<-ifelse(df_all$ShiZhi %in% c("迷你盘","小盘股") & df_all$market %in% c("创业板","北交所","科创板"),"阿尔法高波动",
                      ifelse(df_all$ShiZhi %in% c("中盘股","大盘股") & df_all$market %in% c("主板","NA"),"β高股息低波动",'-'))

head(df_all)
unique(df_all$market)

### 量化资金介入
df_all$NTpye10<-ifelse(((df_all$high-df_all$low)/df_all$low - df_all$change)>1.5,'量化','-')

#===============================================================================
#
#            最近一周赚钱效应的标签
#
#===============================================================================

#注意日期参数的设置
yesterday1<-str_remove(str_remove(Sys.Date()-1, "-"),"-")
yesterday2<-str_remove(str_remove(Sys.Date()-2, "-"),"-")
yesterday3<-str_remove(str_remove(Sys.Date()-3, "-"),"-")
yesterday4<-str_remove(str_remove(Sys.Date()-4, "-"),"-")
yesterday5<-str_remove(str_remove(Sys.Date()-7, "-"),"-")
yesterday6<-str_remove(str_remove(Sys.Date()-8, "-"),"-")

dataprices = pro(api_name="daily",trade_date=today)%>%filter(pct_chg>4)%>%left_join(stocks_names)
view(dataprices)

dataprices1 <- pro(api_name="daily",trade_date=yesterday1)%>%filter(pct_chg>4)%>%left_join(stocks_names)
dataprices2 <- pro(api_name="daily",trade_date=yesterday2)%>%filter(pct_chg>4)%>%left_join(stocks_names)
dataprices3 <- pro(api_name="daily",trade_date=yesterday3)%>%filter(pct_chg>4)%>%left_join(stocks_names)
dataprices4 <- pro(api_name="daily",trade_date=yesterday4)%>%filter(pct_chg>4)%>%left_join(stocks_names)
dataprices5 <- pro(api_name="daily",trade_date=yesterday5)%>%filter(pct_chg>4)%>%left_join(stocks_names)
dataprices6 <- pro(api_name="daily",trade_date=yesterday6)%>%filter(pct_chg>4)%>%left_join(stocks_names)

dataprices_all<-rbind(dataprices4,dataprices1,dataprices2,dataprices3,dataprices5,dataprices6,dataprices)


#################################################
#
#       短线操盘赚钱效应与波动率
#
##################################################
dataprices = pro(api_name="daily",trade_date=today)%>%left_join(stocks_names)

dataprices1 <- pro(api_name="daily",trade_date=yesterday1)%>%left_join(stocks_names)
dataprices2 <- pro(api_name="daily",trade_date=yesterday2)%>%left_join(stocks_names)
dataprices3 <- pro(api_name="daily",trade_date=yesterday3)%>%left_join(stocks_names)
dataprices4 <- pro(api_name="daily",trade_date=yesterday4)%>%left_join(stocks_names)
dataprices5 <- pro(api_name="daily",trade_date=yesterday5)%>%left_join(stocks_names)
dataprices6 <- pro(api_name="daily",trade_date=yesterday6)%>%left_join(stocks_names)

dataprices_all<-rbind(dataprices4,dataprices1,dataprices2,dataprices3,dataprices,dataprices5,dataprices6)

library(dplyr)
library(zoo)  
stocks_BDL <- dataprices_all %>%
  mutate(
    daily_range_pct = ifelse(low == 0, NA_real_, (high - low) / low * 100)
  )

#===============================================================================
#
#                           第一个级别
#
#===============================================================================

count_1<-stocks_BDL%>%
  select(name,close,pct_chg,daily_range_pct)%>%
  mutate(abs_change=abs(pct_chg))%>%
  filter(abs_change>5)

count_1_HY<-as.data.frame(table(count_1$name))%>%filter(Freq>3)%>%unique()

count_1_HY%>%arrange(desc(Freq))%>%top_n(10)
colnames(count_1_HY)<-c("name",'爆发力指数')
df_today1<-dataprices%>%inner_join(count_1_HY)

df_today1$HY<-'近期很活跃'
#===============================================================================
#
#                      第二个级别
#
#===============================================================================
count_2<-stocks_BDL%>%
  select(name,close,pct_chg,daily_range_pct)%>%
  mutate(abs_change=abs(pct_chg))%>%
  filter(abs_change>3 & abs_change<5)

count_2_HY<-as.data.frame(table(count_2$name))%>%filter(Freq>3)

count_2_HY%>%arrange(desc(Freq))%>%top_n(10)

colnames(count_2_HY)<-c("name",'爆发力指数')
df_today2<-dataprices%>%inner_join(count_2_HY)

df_today2$HY<-'有爆发潜力'
#===============================================================================
#
#                             第三个级别
#
#===============================================================================

count_3<-stocks_BDL%>%
  select(name,close,pct_chg,daily_range_pct)%>%
  mutate(abs_change=abs(pct_chg))%>%
  filter(abs_change>1.28 & abs_change<3)

count_3_HY<-as.data.frame(table(count_3$name))%>%filter(Freq>3)

count_3_HY%>%arrange(desc(Freq))%>%top_n(10)

colnames(count_3_HY)<-c("name",'爆发力指数')
df_today3<-dataprices%>%inner_join(count_3_HY)

df_today3$HY<-'折磨人持续没有上涨'

#===============================================================================
#
#                     第四个级别
#
#===============================================================================

count_4<-stocks_BDL%>%
  select(name,close,pct_chg,daily_range_pct)%>%
  mutate(abs_change=abs(pct_chg))%>%
  filter(abs_change>0.1 & abs_change<1.28)

count_4_HY<-as.data.frame(table(count_4$name))%>%filter(Freq>3)

count_4_HY%>%arrange(desc(Freq))%>%top_n(10)

colnames(count_4_HY)<-c("name",'爆发力指数')
df_today4<-dataprices%>%inner_join(count_4_HY)

df_today4$HY<-'持续横盘-铁锁横江'

df_today<-rbind(df_today1,df_today2,df_today3,df_today4)

df_HY_all<-df_today%>%
   left_join(stocks_names)%>%
   left_join(Stocks_C)

df_HY_data<-df_HY_all%>%
  mutate("近7个交易日表现"=paste(ymd(trade_date),'近七个交易日',HY,'爆发力',爆发力指数,'颗星',area))%>%
  select(name,ts_code,open,close,high,low,vol,amount,act_ent_type,"近7个交易日表现",industry_4,market)
head(df_HY_data)
write.table(df_HY_data, "/Users/wulixin/Desktop/2026年短线操作指南.txt", 
            sep = "\t", 
            row.names = FALSE, 
            quote = FALSE, 
            fileEncoding = "UTF-8")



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



treemap_data1 <- df_HY_all%>%
  mutate(category = gsub(" ", "-",HY),
         subcategory = gsub(" ", "-",industry_4),
         ratio=as.numeric(爆发力指数),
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

#######图形一：全局操盘视图  行业————时间
#
library(viridis)
hchart(
  data_to_hierarchical(treemap_data1,c("category","subcategory","name"), size=Volume, 
                       colors =rev(viridis(8))),type = "treemap",allowDrillToNode = TRUE,
  tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "短线赚钱效应与活跃度关系——天网全局作战系统",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "40px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 750,width = 1350) 





#########################################################################

##赚钱效应标签
df_all$NTpye2<-ifelse(df_all$name %in% dataprices_all$name,"表现超预期",'行情酝酿中')

## 最近两天行情 人气高标标签
dataprices11 <- pro(api_name="daily",trade_date=yesterday1)%>%filter(pct_chg>8)%>%left_join(stocks_names)
dataprices22 <- pro(api_name="daily",trade_date=yesterday2)%>%filter(pct_chg>8)%>%left_join(stocks_names)

dataprices_PM<-rbind(dataprices11,dataprices22)

df_all$NTpye6<-ifelse(df_all$name %in% dataprices_PM$name,"人气高",'-')

## 最近一周涨停标的 涨停先锋
dataprices = pro(api_name="daily",trade_date=today)%>%filter(pct_chg>=10)%>%left_join(stocks_names)
dataprices12 <- pro(api_name="daily",trade_date=yesterday1)%>%filter(pct_chg>=10)%>%left_join(stocks_names)
dataprices23 <- pro(api_name="daily",trade_date=yesterday2)%>%filter(pct_chg>=10)%>%left_join(stocks_names)
dataprices34 <- pro(api_name="daily",trade_date=yesterday3)%>%filter(pct_chg>=10)%>%left_join(stocks_names)
dataprices45 <- pro(api_name="daily",trade_date=yesterday4)%>%filter(pct_chg>=10)%>%left_join(stocks_names)

dataprices_ZT<-rbind(dataprices,dataprices12,dataprices23,dataprices34,dataprices45)
dataprices_ZT_COUNT<-as.data.frame(table(dataprices_ZT$name))
dataprices_ZT_C<-dataprices_ZT_COUNT%>%filter(Freq>=1 & Freq<4)
dataprices_ZT_CC<-dataprices_ZT_COUNT%>%filter(Freq>=4)
df_all$NTpye7<-ifelse(df_all$name %in% dataprices_ZT_CC$Var1,"高博弈",
                      ifelse(df_all$name %in% dataprices_ZT_C$Var1,"有涨停",'-'))

## 连续三天小涨,连续四天小涨,连续五天 周线行情
datapricesL = pro(api_name="daily",trade_date=today)%>%filter(pct_chg<3 & pct_chg>-1)%>%left_join(stocks_names)
dataprices1L <- pro(api_name="daily",trade_date=yesterday1)%>%filter(pct_chg<3 & pct_chg>-1)%>%left_join(stocks_names)
dataprices2L <- pro(api_name="daily",trade_date=yesterday2)%>%filter(pct_chg<3 & pct_chg>-1)%>%left_join(stocks_names)
dataprices3L <- pro(api_name="daily",trade_date=yesterday3)%>%filter(pct_chg<3 & pct_chg>-1)%>%left_join(stocks_names)
dataprices4L <- pro(api_name="daily",trade_date=yesterday4)%>%filter(pct_chg<3 & pct_chg>-1)%>%left_join(stocks_names)
##  上面是五天的数据
dataprices_3LL<-rbind(dataprices1L,dataprices2L,datapricesL)
dataprices_3LL_COUNT<-as.data.frame(table(dataprices_3LL$name))
dataprices_3LL_C<-dataprices_3LL_COUNT%>%filter(Freq>=3)
df_all$NTpye8<-ifelse(df_all$name %in% dataprices_3LL_C$Var1,"连续3天小涨",'-')


#### 周线级别行情
dataprices_5LL<-rbind(dataprices1L,dataprices2L,datapricesL,dataprices3L,dataprices4L)
dataprices_5LL_COUNT<-as.data.frame(table(dataprices_5LL$name))
dataprices_5LLC<-dataprices_5LL_COUNT%>%filter(Freq>=4)

df_all$NTpye9<-ifelse(df_all$name %in% dataprices_5LLC$Var1,"火山口",'-')



######   大金融，大消费，高科技，新能源，大健康，数字经济，新老基建，国产替代

#大健康
DJK<-c("医疗保健","中成药","生物制药","化学制药")
# 大金融
DJR<-c("银行","保险","证券","多元金融")
# 大消费
DXF<-c("红黄酒","啤酒","白酒","食品","黄金","乳制品","服饰","家用电器","软饮料","家居用品")
#新科技
GKJ<-c("元器件","半导体","机床制造","电气设备")
#新能源(材料) 新能源电池
XNY<-c("矿物制品","铅锌","小金属","铜")
#新基建(东数西算,VR,AR,数字中国，智慧城市)
XLJJ<-c("IT设备","电信运营","通信设备")
#国产替代ChatGPT
GCTD<-c("软件服务","互联网")

df_all$NTpye3<-ifelse(df_all$industry %in% DJK,'大健康',
                      ifelse(df_all$industry %in% DJR,'大金融',
                             ifelse(df_all$industry %in% DXF,'大消费',
                                    ifelse(df_all$industry %in% GKJ,'新科技',
                                           ifelse(df_all$industry %in% XNY,'新能源',
                                                  ifelse(df_all$industry %in% XLJJ,'新基建',
                                                         ifelse(df_all$industry %in% GCTD,'国产替代','-')))))))


head(df_all)


######产业链标签：
#########################六大产业链
# 房地产产业链
FDC<-c("全国地产","水泥","染料涂料","装修装饰","房产服务","建筑工程",
       "其他建材")
# 电子商务产业链
DZSW<-c("园区开发","互联网","广告包装","仓储物流")
# 智能汽车产业链
ZNQC<-c("汽车服务","汽车配件","汽车整车","电器仪表","摩托车")
# 军工高铁产业链
JG<-c("船舶","航空","铝","特种钢")
#特高压电力产业链
TGY<-c("电气设备","火力发电","新型电力","水力发电","铜")
# 实体经济产业
STJJ<-c("旅游服务","商贸代理","超市连锁","酒店餐饮","百货","其他商业",
        "医药商业","综合类","商品城","批发业","旅游景点")

df_all$NTpye4<-ifelse(df_all$industry %in% FDC,'房地产产业链',
                      ifelse(df_all$industry %in% DZSW,'电子商务产业链',
                             ifelse(df_all$industry %in% ZNQC,'智能汽车产业链',
                                    ifelse(df_all$industry %in% JG,'军工高铁产业链',
                                           ifelse(df_all$industry %in% TGY,'特高压电力产业链',
                                                  ifelse(df_all$industry %in% STJJ,'实体经济','-'))))))


##### 强国战略
#能源安全 煤炭与石油
NY<-c("石油加工","石油贸易","煤炭开采","石油开采","矿物制品","焦炭加工","钢加工","普钢")
#粮食安全
LS<-c("农业综合","渔业","农药化肥","饲料","种植业")
#民生安全
MS<-c("供气供热","环境保护","林业","水务")
#文化体育强国
WH<-c("出版业","影视音像","文教休闲")
#交通强国
JT<-c("公路","公共交通","水运","港口","机场","空运","路桥","铁路")
#化工强国
HG<-c("陶瓷","塑料","橡胶","纺织","化工原料","日用化工","化纤","造纸","玻璃") 
#制造业强国(工业母机)
ZZY<-c("纺织机械","轻工机械","化工机械","专用机械","机床制造","电器仪表","机械基件",
       "工程机械","运输设备","农用机械")
head(df_all)
df_all$NTpye5<-ifelse(df_all$industry %in% NY,'能源',
                      ifelse(df_all$industry %in% LS,'粮食',
                             ifelse(df_all$industry %in% MS,'民生',
                                    ifelse(df_all$industry %in% WH,'文化体育',
                                           ifelse(df_all$industry %in% JT,'交通',
                                                  ifelse(df_all$industry %in% HG,'化工',
                                                         ifelse(df_all$industry %in% ZZY,'制造业(工业母机)','-')))))))


###########################################################################################
#
#                              政策支持方向！
#
###########################################################################################

XianXing<-c("互联网","机床制造","半导体","软件服务","IT设备","元器件","汽车服务",
            "汽车配件","通信设备","新型电力","汽车整车","电气设备","船舶","航空","生物制药","化学制药","仓储物流","医药商业")

df_all$CY_FaZhanQS<-ifelse(df_all$industry %in% XianXing,"政策支持","行业成熟稳定")


############################################################################################
#
#                                  技术先进
#
############################################################################################

GaoXinJiShu<-c("机床制造","半导体","IT设备","元器件","通信设备","新型电力","电气设备","工程机械","专用机械","航空","生物制药","化学制药")
df_all$CY_JiShuXJ<-ifelse(df_all$industry %in% GaoXinJiShu,"高新技术产业","传统行业")


##################################################################################################
#                                     产品供求状况
#
###################################################################################################

ChangXian<-c("黄金","服饰","家居用品","房产服务","全国地产","区域地产","家用电器","电器连锁","林业","水务",
             "摩托车","化纤","橡胶","玻璃","汽车整车","电气设备","建筑工程","其他建材","装修装饰","水泥","染料涂料",
             "化工机械","纺织机械","工程机械","农用机械","轻工机械","机械基件","专用机械","化工原料","电器仪表","机床制造","运输设备")

DuanXian<-c("啤酒", "食品","软饮料","乳制品","白酒","红黄酒","饲料","生物制药","医疗保健","医药商业","中成药","化学制药",
            "日用化工","造纸", "塑料","汽车配件","石油加工","石油贸易","农药化肥","农业综合","渔业","种植业","铝",
            "小金属","铜","钢加工","陶瓷","普钢","焦炭加工","矿物制品","特种钢","供气供热","煤炭开采","铅锌","纺织")

df_all$CY_ChanPinGQ<-ifelse(df_all$industry %in% ChangXian,"耐用品",
                            ifelse(df_all$industry %in% DuanXian,"消耗品","-"))


tail(df_all)
head(df_all)
colnames(df_all)

df_all_type<-df_all%>%select("ts_code","symbol","name","ShiZhi","industry_1","industry_3","industry_4","area","close","market","NTpye9","NTpye8","NTpye7","NTpye6",
                             "list_date","act_name","act_ent_type","ShiZhi","NTpye1","NTpye2","NTpye3","NTpye4","NTpye5","CY_FaZhanQS",
                             "CY_JiShuXJ","CY_ChanPinGQ","NTpye10")

df_all_type$list_date<-ymd(df_all_type$list_date)

robot_related_industries <- c(
  "电动机与工控自动化","系统集成服务","光学元件","仪器仪表","集成电路设计","集成电路制造","集成电路封测",
  "半导体材料","半导体设备","电子化学品","被动元件","印制电路板","消费电子组件及零部件","汽车电子","通用软件",
  "行业应用软件","云计算服务","通信系统设备及组件","通信技术服务","配电设备","加工机械","其他专用机械",
  "安防设备及其他", "其他IT与互联网服务","改性塑料","其他非金属材料","其他有色金属及合金","数据中心",        
  "智能制造", "机器视觉")


colnames(df_all_type)

write.csv(df_all_type,'/Users/wulixin/Desktop/df_all_type.csv')

## 微信公众号知识库
# 写入 TXT，制表符分隔
write.table(df_all_type, "/Users/wulixin/Desktop/2026年个股画像标签.txt", 
            sep = "\t", 
            row.names = FALSE, 
            quote = FALSE, 
            fileEncoding = "UTF-8")

print("✅ 已保存为 TXT")


## 减少变量数量
library(stringi)
library(stringr)
# 合并两列
#数据量太大，先把北交所数据去了
df_all_type_F<- df_all_type%>%
  mutate('代码股价与最新表现,收益类型'= paste(ts_code,close,NTpye6,NTpye7,NTpye2,NTpye1, sep = " "),
         '所在区域在哪个板块哪一年上市?'= paste(area,market,list_date,ShiZhi,NTpye8, sep = " "),
         '企业实控人,类型与所在行业'=paste(act_name,act_ent_type,list_date,industry_1,industry_3,industry_4, sep = " "),
         '所属概念,产业链,强国战略'=paste(NTpye3,NTpye4,NTpye5,NTpye9,NTpye10,sep = " "),
         '产业政策与趋势,类型,产品周期'=paste(CY_FaZhanQS,CY_JiShuXJ,CY_ChanPinGQ, sep = " "))%>%
  #filter(market != '北交所')%>%
  select('name','symbol','代码股价与最新表现,收益类型','所在区域在哪个板块哪一年上市?','企业实控人,类型与所在行业','所属概念,产业链,强国战略','产业政策与趋势,类型,产品周期')


colnames(df_all_type_F)<-c('name','code','股价信息','上市信息','行业股东','概念产业链','政策产品')
colnames(df_all_type_F)

library(jsonlite)


# 将列表转换为JSON
json_data <- toJSON(df_all_type_F, pretty = TRUE)
#print(json_data)

#write_json(json_data,'/Users/wulixin/Desktop/companies.json')



library(jsonlite)
colnames(df_all_type_F)
head(df_all_type_F)
# 创建一个列表，其中每个元素是name作为键，age和city作为值对象
result <- list()
for (i in seq_len(nrow(df_all_type_F))) {
  result[[df_all_type_F$name[i]]] <- list('name' = df_all_type_F$name[i], "代码" = df_all_type_F$code[i],"股价信息"=df_all_type_F$股价信息[i],
                                          "上市信息"=df_all_type_F$上市信息[i],"行业股东"=df_all_type_F$行业股东[i],"概念产业链" =df_all_type_F$概念产业链[i],
                                          '政策产品'=df_all_type_F$政策产品[i])
  
}

# 将列表转换为JSON
json_data <- toJSON(result, pretty = TRUE, auto_unbox = TRUE)

#write_json(json_data,'/Users/wulixin/Desktop/companies.json')


# 指定保存JavaScript文件的路径
js_file_path <- "/Users/wulixin/Desktop/data.js"

# 创建JavaScript代码块
js_code <- sprintf("module.exports = %s;", json_data)

# 将JavaScript代码写入文件
writeLines(js_code, js_file_path)


#########################上面是有用的内容



library(jsonlite)
colnames(df_all_type_F)
# 创建一个列表，其中每个元素是name作为键，age和city作为值对象
result <- list()
for (i in seq_len(nrow(df_all_type_F))) {
  result[[df_all_type_F$name[i]]] <- list(symbol = df_all_type_F$symbol[i], "代码最新股价与表现,收益类型" = df_all_type_F$`代码最新股价与表现,收益类型`[i],
                                          "所在区域在哪个板块哪一年上市?"=df_all_type_F$`所在区域在哪个板块哪一年上市?`[i],"企业实控人,类型与所在行业"=df_all_type_F$`企业实控人,类型与所在行业`[i],
                                          "所属概念,产业链,强国战略"=df_all_type_F$`所属概念,产业链,强国战略`[i],"产业政策与趋势,类型,产品周期" =df_all_type_F$`产业政策与趋势,类型,产品周期`[i])
  
}

# 将列表转换为JSON
json_data <- toJSON(result, pretty = TRUE, auto_unbox = TRUE)

#write_json(json_data,'/Users/wulixin/Desktop/newcompanies.json')


# 指定保存JavaScript文件的路径
js_file_path <- "/Users/wulixin/Desktop/companies.js"

# 创建JavaScript代码块
js_code <- sprintf("module.exports = %s;", json_data)

# 将JavaScript代码写入文件
writeLines(js_code, js_file_path)

#write_csv(df_all_type_F,'/Users/wulixin/Desktop/companies.csv')

#########################################################################
#
#
#                 全新可视化系统
#
#########################################################################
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



treemap_data3 <- df_all_type%>%
  filter(area %in% c('四川',"重庆","湖北"))%>%
  mutate(category = gsub(" ", "-",area),
         subcategory = gsub(" ", "-",industry_4),
         subcategory1 = gsub(" ", "-",ShiZhi),
         Volume=as.numeric(close)) %>%
  select(category,subcategory,subcategory1,name,Volume)

pkmn_min <- treemap_data3%>% 
  select(category,subcategory,subcategory1,name) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "行业", subcategory))) %>%
  mutate(subcategory1= ifelse(is.na(subcategory1), category, paste(subcategory, "-", subcategory1))) %>%
  mutate(val = 1)


hchart(
  data_to_hierarchical(treemap_data3,c("category","subcategory","subcategory1","name"), 
                       size=Volume, colors = rev(viridis(4))),type = "treemap",
  allowDrillToNode = TRUE,tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "懂湖北,兴湖北,❤️湖北,牛股",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "35px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 950,width = 1800)%>%
  hc_add_theme(hc_theme_sandsignika())




################################################################################################
#
#                                         产业类型
#
#       占山为王的霸王，划界而治垄断经营的霸王，居奇货号令全国的君王
#
###################################################################################################

# 1 劳动密集型 服装纺织，酒店餐饮，食品加工，文体教育用品，金属制品加工，日用百货业=
LaoDongMJ<-c("广告包装","影视音像","超市连锁","旅游景点","酒店餐饮","旅游服务","文教休闲","出版业","商品城","百货","中成药",
             "商贸代理","批发业","其他商业","仓储物流","电信运营","综合类" ,"渔业" ,"种植业" ,"林业","水务","农业综合",
             "啤酒", "食品","软饮料","乳制品","白酒","红黄酒","饲料","黄金","服饰","家居用品","房产服务")

# 2 资本密集型交通，钢铁，机械，石油，化学，基础工业和重化工业
ZiBenMJ<-c("铁路","公路","公共交通","路桥","机场","港口","空运","水运","铝","小金属","铜","钢加工","陶瓷","普钢","焦炭加工","矿物制品",
           "特种钢","供气供热","煤炭开采","铅锌", "水力发电","火力发电","石油开采","石油加工","石油贸易" ,"化工机械","纺织机械","工程机械",
           "农用机械","轻工机械","机械基件","专用机械","农药化肥","化工原料","染料涂料","汽车整车","电器仪表","运输设备",
           "汽车配件","纺织","日用化工","造纸", "塑料","建筑工程","其他建材","装修装饰","水泥",
           "医疗保健","医药商业","全国地产","区域地产","证券","银行","保险","多元金融","园区开发","环境保护")
# 3 技术/知识密集型 
GKeJiMJ<-c("互联网","机床制造","半导体","IT设备","元器件","通信设备",
           "新型电力","电气设备","工程机械","专用机械","航空","软件服务","家用电器","电器连锁","生物制药","化学制药")


stocks_names$CY_ChanYeType<-ifelse(stocks_names$industry %in% LaoDongMJ,"劳动密集型",
                                   ifelse(stocks_names$industry %in% ZiBenMJ,"资本密集型",
                                          ifelse(stocks_names$industry %in% GKeJiMJ,"知识技术密集型","其它行业")))







#####################################两种思路，操作实践层面

##################################按产业地位分类的产业
#第一：基础产业 产业结构体系中为其它产业的发展提供基本条件并为大多数产业提供服务的产业；
#第二：瓶颈产业  产业结构体系中未得到应有发展而已经严重制约其它产业和国民经济发展的产业
#第三：支柱产业   在产业结构体系的总产出占比较大的产业
#第四：主导产业   在产业结构体系中处于主体地位并起着产业发展的引导和支撑作用
#第五：先行产业：  在产业结构体系中因关系到国民经济发展而必须优先发展的产业

unique(stocks_names$industry)



#  四大重要指标  大金融，大消费，高科技，新能源，大健康，数字经济，新老基建，国产替代；
#  房地产产业链，电子商务产业链，智能手机产业链，智能汽车产业链，军工产业链，交通强国;
#  能源产业链，粮食产业链，文化产业链；


#大健康
DJK<-c("医疗保健","中成药","生物制药","化学制药")
# 大金融
DJR<-c("银行","保险","证券","多元金融")
# 大消费
DXF<-c("红黄酒","啤酒","白酒","食品","黄金","乳制品","服饰","家用电器","软饮料","家居用品")
#新科技
GKJ<-c("元器件","半导体","机床制造","电气设备")
#新能源(材料) 新能源电池
XNY<-c("矿物制品","铅锌","小金属","铜")
#新基建(东数西算,VR,AR,数字中国，智慧城市)
XLJJ<-c("IT设备","电信运营","通信设备")
#国产替代ChatGPT
GCTD<-c("软件服务","互联网")


#########################六大产业链
# 房地产产业链
FDC<-c("全国地产","水泥","染料涂料","装修装饰","房产服务","建筑工程",
       "其他建材")
# 电子商务产业链
DZSW<-c("园区开发","互联网","广告包装","仓储物流")
# 智能汽车产业链
ZNQC<-c("汽车服务","汽车配件","汽车整车","电器仪表","摩托车")
# 军工高铁产业链
JG<-c("船舶","航空","铝","特种钢")
#特高压电力产业链
TGY<-c("电气设备","火力发电","新型电力","水力发电","铜")
# 实体经济产业
STJJ<-c("旅游服务","商贸代理","超市连锁","酒店餐饮","百货","其他商业",
        "医药商业","综合类","商品城","批发业","旅游景点")



#能源安全 煤炭与石油
NY<-c("石油加工","石油贸易","煤炭开采","石油开采","矿物制品","焦炭加工","钢加工","普钢")
#粮食安全
LS<-c("农业综合","渔业","农药化肥","饲料","种植业")
#民生安全
MS<-c("供气供热","环境保护","林业","水务")
#文化体育强国
WH<-c("出版业","影视音像","文教休闲")
#交通强国
JT<-c("公路","公共交通","水运","港口","机场","空运","路桥","铁路")
#化工强国
HG<-c("陶瓷","塑料","橡胶","纺织","化工原料","日用化工","化纤","造纸","玻璃") 
#制造业强国(工业母机)
ZZY<-c("纺织机械","轻工机械","化工机械","专用机械","机床制造","电器仪表","机械基件",
       "工程机械","运输设备","农用机械")




###########################################################################################
#
#                              政策支持方向！
#
###########################################################################################

XianXing<-c("互联网","机床制造","半导体","软件服务","IT设备","元器件","汽车服务",
            "汽车配件","通信设备","新型电力","汽车整车","电气设备","船舶","航空","生物制药","化学制药","仓储物流","医药商业")

stocks_names$CY_FaZhanQS<-ifelse(stocks_names$industry %in% XianXing,"政策支持行业","行业成熟格局稳定")


############################################################################################
#
#                                  技术先进
#
############################################################################################

GaoXinJiShu<-c("机床制造","半导体","IT设备","元器件","通信设备","新型电力","电气设备","工程机械","专用机械","航空","生物制药","化学制药")
stocks_names$CY_JiShuXJ<-ifelse(stocks_names$industry %in% GaoXinJiShu,"高新技术产业","传统行业产业")
head(stocks_names)

##################################################################################################
#                                     产品供求状况
#
###################################################################################################

ChangXian<-c("黄金","服饰","家居用品","房产服务","全国地产","区域地产","家用电器","电器连锁","林业","水务",
             "摩托车","化纤","橡胶","玻璃","汽车整车","电气设备","建筑工程","其他建材","装修装饰","水泥","染料涂料",
             "化工机械","纺织机械","工程机械","农用机械","轻工机械","机械基件","专用机械","化工原料","电器仪表","机床制造","运输设备")

DuanXian<-c("啤酒", "食品","软饮料","乳制品","白酒","红黄酒","饲料","生物制药","医疗保健","医药商业","中成药","化学制药",
            "日用化工","造纸", "塑料","汽车配件","石油加工","石油贸易","农药化肥","农业综合","渔业","种植业","铝",
            "小金属","铜","钢加工","陶瓷","普钢","焦炭加工","矿物制品","特种钢","供气供热","煤炭开采","铅锌","纺织")

stocks_names$CY_ChanPinGQ<-ifelse(stocks_names$industry %in% ChangXian,"长寿命周期产品",
                                  ifelse(stocks_names$industry %in% DuanXian,"短期消费服务","其它服务"))

################################################################################################
#
#                                         产业类型
#
#       占山为王的霸王，划界而治垄断经营的霸王，居奇货号令全国的君王
#
###################################################################################################

# 1 劳动密集型 服装纺织，酒店餐饮，食品加工，文体教育用品，金属制品加工，日用百货业=
LaoDongMJ<-c("广告包装","影视音像","超市连锁","旅游景点","酒店餐饮","旅游服务","文教休闲","出版业","商品城","百货","中成药",
             "商贸代理","批发业","其他商业","仓储物流","电信运营","综合类" ,"渔业" ,"种植业" ,"林业","水务","农业综合",
             "啤酒", "食品","软饮料","乳制品","白酒","红黄酒","饲料","黄金","服饰","家居用品","房产服务")

# 2 资本密集型交通，钢铁，机械，石油，化学，基础工业和重化工业
ZiBenMJ<-c("铁路","公路","公共交通","路桥","机场","港口","空运","水运","铝","小金属","铜","钢加工","陶瓷","普钢","焦炭加工","矿物制品",
           "特种钢","供气供热","煤炭开采","铅锌", "水力发电","火力发电","石油开采","石油加工","石油贸易" ,"化工机械","纺织机械","工程机械",
           "农用机械","轻工机械","机械基件","专用机械","农药化肥","化工原料","染料涂料","汽车整车","电器仪表","运输设备",
           "汽车配件","纺织","日用化工","造纸", "塑料","建筑工程","其他建材","装修装饰","水泥",
           "医疗保健","医药商业","全国地产","区域地产","证券","银行","保险","多元金融","园区开发","环境保护")
# 3 技术/知识密集型 
GKeJiMJ<-c("互联网","机床制造","半导体","IT设备","元器件","通信设备",
           "新型电力","电气设备","工程机械","专用机械","航空","软件服务","家用电器","电器连锁","生物制药","化学制药")


stocks_names$CY_ChanYeType<-ifelse(stocks_names$industry %in% LaoDongMJ,"劳动密集型",
                                   ifelse(stocks_names$industry %in% ZiBenMJ,"资本密集型",
                                          ifelse(stocks_names$industry %in% GKeJiMJ,"知识技术密集型","其它行业")))




####################################################七：产业关联方式分类法：
#向前关联效应，向后关联效应，上游产业链，
# 1 技术关联分类法；2原料关联分类法：3用途关联分类法：4方向关联分类法：5战略关联分类法：
## 这个位置将生成 所属产业链以及所属产业链的地位


################################################### 行业集中度 

latest_week<-Sys.Date()-days(15)
latest_day<-Sys.Date()-days(1)
latest_week<-Sys.Date()-days(15)
latest_month<-Sys.Date()-days(30)
start_date<-Sys.Date()-days(552)

##  数据的获取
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


head(stocks_names)

ts_name<-stocks_names%>%
  select(ts_code)
start_date<-Sys.Date()-years(1)
ts_codes<-ts_name$ts_code

##得出最新的数据
df_all<-dataprices%>%
  left_join(stocks_names)

df_all$list_date<-ymd(df_all$list_date)

df_all$ShiZhi<-cut(df_all$amount,breaks=quantile(df_all$amount),
                   labels=c("迷你盘","小盘股","中盘股","大盘股"))  
df_all$Time<-as.numeric(today()-ymd(df_all$list_date))

{## 数据获取
  JGstocks<- stocks_names%>%
    filter(industry %in% JG)%>%
    mutate(
      stock.prices = map(ts_code, 
                         function(.x) get_stock_prices(.x)
      ),
      log.returns  = map(stock.prices, 
                         function(.x) get_log_returns(.x)),
      mean.log.returns = map_dbl(log.returns, ~ mean(.$Log.Returns)),
      sd.log.returns   = map_dbl(log.returns, ~ sd(.$Log.Returns)),
      n.trade.days = map_dbl(stock.prices, nrow)
    )%>%as_tibble()%>%
    unnest(stock.prices)%>%group_by(name)%>%
    mutate(return=(Close-Open)/Open)%>%
    ungroup(name)
  
  
  JGstocks$return_type<-cut(JGstocks$return, breaks=c(-0.1,-0.05,-0.015,0,0.025,0.035,0.08,0.12), 
                            labels =c("大跌","中跌","微跌","小涨","中涨","大涨","游资偏好"))
  df_all$GaiNian<-'军工产业链'
  
  JGDT<-JGstocks%>%
    filter(Date>ymd(Sys.Date()-300))%>%
    select(name,return_type)%>%
    tabyl(name, return_type)%>%
    select(name,大涨,游资偏好)%>%
    arrange(desc(游资偏好))%>%
    left_join(df_all)%>%
    select(name,symbol,游资偏好,大涨,close,pct_chg,ShiZhi,GaiNian,
           CY_FaZhanQS,CY_JiShuXJ,CY_ChanPinGQ,CY_ChanYeType,area,market,industry,Time)
  
  colnames(JGDT)<-c("公司名称","代码","游资偏好度","爆发力","收盘价","涨跌幅","市值","大方向","产业趋势",
                    "产业技术","产品类型","产业类型","区域","板块","行业","上市时间") }




{## 数据获取
  DZSWstocks<- stocks_names%>%
    filter(industry %in% DZSW)%>%
    mutate(
      stock.prices = map(ts_code, 
                         function(.x) get_stock_prices(.x)
      ),
      log.returns  = map(stock.prices, 
                         function(.x) get_log_returns(.x)),
      mean.log.returns = map_dbl(log.returns, ~ mean(.$Log.Returns)),
      sd.log.returns   = map_dbl(log.returns, ~ sd(.$Log.Returns)),
      n.trade.days = map_dbl(stock.prices, nrow)
    )%>%as_tibble()%>%
    unnest(stock.prices)%>%group_by(name)%>%
    mutate(return=(Close-Open)/Open)%>%
    ungroup(name)
  
  DZSWstocks$return_type<-cut(DZSWstocks$return, breaks=c(-0.1,-0.05,-0.015,0,0.025,0.035,0.08,0.12), 
                              labels =c("大跌","中跌","微跌","小涨","中涨","大涨","游资偏好"))
  df_all$GaiNian<-'电子商务产业链'
  
  DZSWDT<-DZSWstocks%>%
    filter(Date>ymd(Sys.Date()-300))%>%
    select(name,return_type)%>%
    tabyl(name, return_type)%>%
    select(name,大涨,游资偏好)%>%
    arrange(desc(游资偏好))%>%
    left_join(df_all)%>%
    select(name,symbol,游资偏好,大涨,close,pct_chg,ShiZhi,GaiNian,
           CY_FaZhanQS,CY_JiShuXJ,CY_ChanPinGQ,CY_ChanYeType,area,market,industry,Time)
  
  colnames(DZSWDT)<-c("公司名称","代码","游资偏好度","爆发力","收盘价","涨跌幅","市值","大方向","产业趋势",
                      "产业技术","产品类型","产业类型","区域","板块","行业","上市时间") }


{## 数据获取
  TGYstocks<- stocks_names%>%
    filter(industry %in% TGY)%>%
    mutate(
      stock.prices = map(ts_code, 
                         function(.x) get_stock_prices(.x)
      ),
      log.returns  = map(stock.prices, 
                         function(.x) get_log_returns(.x)),
      mean.log.returns = map_dbl(log.returns, ~ mean(.$Log.Returns)),
      sd.log.returns   = map_dbl(log.returns, ~ sd(.$Log.Returns)),
      n.trade.days = map_dbl(stock.prices, nrow)
    )%>%as_tibble()%>%
    unnest(stock.prices)%>%group_by(name)%>%
    mutate(return=(Close-Open)/Open)%>%
    ungroup(name)
  
  
  TGYstocks$return_type<-cut(TGYstocks$return, breaks=c(-0.1,-0.05,-0.015,0,0.025,0.035,0.08,0.12), 
                             labels =c("大跌","中跌","微跌","小涨","中涨","大涨","游资偏好"))
  df_all$GaiNian<-'特高压电力产业链'
  
  TGYDT<-TGYstocks%>%
    filter(Date>ymd(Sys.Date()-300))%>%
    select(name,return_type)%>%
    tabyl(name, return_type)%>%
    select(name,大涨,游资偏好)%>%
    arrange(desc(游资偏好))%>%
    left_join(df_all)%>%
    select(name,symbol,游资偏好,大涨,close,pct_chg,ShiZhi,GaiNian,
           CY_FaZhanQS,CY_JiShuXJ,CY_ChanPinGQ,CY_ChanYeType,area,market,industry,Time)
  
  colnames(TGYDT)<-c("公司名称","代码","游资偏好度","爆发力","收盘价","涨跌幅","市值","大方向","产业趋势",
                     "产业技术","产品类型","产业类型","区域","板块","行业","上市时间") }




{## 数据获取
  ZNQCstocks<- stocks_names%>%
    filter(industry %in% ZNQC)%>%
    mutate(
      stock.prices = map(ts_code, 
                         function(.x) get_stock_prices(.x)
      ),
      log.returns  = map(stock.prices, 
                         function(.x) get_log_returns(.x)),
      mean.log.returns = map_dbl(log.returns, ~ mean(.$Log.Returns)),
      sd.log.returns   = map_dbl(log.returns, ~ sd(.$Log.Returns)),
      n.trade.days = map_dbl(stock.prices, nrow)
    )%>%as_tibble()%>%
    unnest(stock.prices)%>%group_by(name)%>%
    mutate(return=(Close-Open)/Open)%>%
    ungroup(name)
  
  
  ZNQCstocks$return_type<-cut(ZNQCstocks$return, breaks=c(-0.1,-0.05,-0.015,0,0.025,0.035,0.08,0.12), 
                              labels =c("大跌","中跌","微跌","小涨","中涨","大涨","游资偏好"))
  df_all$GaiNian<-'智能汽车产业链'
  
  ZNQCDT<-ZNQCstocks%>%
    filter(Date>ymd(Sys.Date()-300))%>%
    select(name,return_type)%>%
    tabyl(name, return_type)%>%
    select(name,大涨,游资偏好)%>%
    arrange(desc(游资偏好))%>%
    left_join(df_all)%>%
    select(name,symbol,游资偏好,大涨,close,pct_chg,ShiZhi,GaiNian,
           CY_FaZhanQS,CY_JiShuXJ,CY_ChanPinGQ,CY_ChanYeType,area,market,industry,Time)
  
  colnames(ZNQCDT)<-c("公司名称","代码","游资偏好度","爆发力","收盘价","涨跌幅","市值","大方向","产业趋势",
                      "产业技术","产品类型","产业类型","区域","板块","行业","上市时间") }



{## 数据获取
  STJJstocks<- stocks_names%>%
    filter(industry %in% STJJ)%>%
    mutate(
      stock.prices = map(ts_code, 
                         function(.x) get_stock_prices(.x)
      ),
      log.returns  = map(stock.prices, 
                         function(.x) get_log_returns(.x)),
      mean.log.returns = map_dbl(log.returns, ~ mean(.$Log.Returns)),
      sd.log.returns   = map_dbl(log.returns, ~ sd(.$Log.Returns)),
      n.trade.days = map_dbl(stock.prices, nrow)
    )%>%as_tibble()%>%
    unnest(stock.prices)%>%group_by(name)%>%
    mutate(return=(Close-Open)/Open)%>%
    ungroup(name)
  
  
  STJJstocks$return_type<-cut(STJJstocks$return, breaks=c(-0.1,-0.05,-0.015,0,0.025,0.035,0.08,0.12), 
                              labels =c("大跌","中跌","微跌","小涨","中涨","大涨","游资偏好"))
  df_all$GaiNian<-'实体经济产业'
  
  STJJDT<-STJJstocks%>%
    filter(Date>ymd(Sys.Date()-300))%>%
    select(name,return_type)%>%
    tabyl(name, return_type)%>%
    select(name,大涨,游资偏好)%>%
    arrange(desc(游资偏好))%>%
    left_join(df_all)%>%
    select(name,symbol,游资偏好,大涨,close,pct_chg,ShiZhi,GaiNian,
           CY_FaZhanQS,CY_JiShuXJ,CY_ChanPinGQ,CY_ChanYeType,area,market,industry,Time)
  
  colnames(STJJDT)<-c("公司名称","代码","游资偏好度","爆发力","收盘价","涨跌幅","市值","大方向","产业趋势",
                      "产业技术","产品类型","产业类型","区域","板块","行业","上市时间") }



{## 数据获取
  FDCstocks<- stocks_names%>%
    filter(industry %in% FDC)%>%
    mutate(
      stock.prices = map(ts_code, 
                         function(.x) get_stock_prices(.x)
      ),
      log.returns  = map(stock.prices, 
                         function(.x) get_log_returns(.x)),
      mean.log.returns = map_dbl(log.returns, ~ mean(.$Log.Returns)),
      sd.log.returns   = map_dbl(log.returns, ~ sd(.$Log.Returns)),
      n.trade.days = map_dbl(stock.prices, nrow)
    )%>%as_tibble()%>%
    unnest(stock.prices)%>%group_by(name)%>%
    mutate(return=(Close-Open)/Open)%>%
    ungroup(name)
  
  
  FDCstocks$return_type<-cut(FDCstocks$return, breaks=c(-0.1,-0.05,-0.015,0,0.025,0.035,0.08,0.12), 
                             labels =c("大跌","中跌","微跌","小涨","中涨","大涨","游资偏好"))
  df_all$GaiNian<-'房地产产业链'
  
  FDCDT<-FDCstocks%>%
    filter(Date>ymd(Sys.Date()-300))%>%
    select(name,return_type)%>%
    tabyl(name, return_type)%>%
    select(name,大涨,游资偏好)%>%
    arrange(desc(游资偏好))%>%
    left_join(df_all)%>%
    select(name,symbol,游资偏好,大涨,close,pct_chg,ShiZhi,GaiNian,
           CY_FaZhanQS,CY_JiShuXJ,CY_ChanPinGQ,CY_ChanYeType,area,market,industry,Time)
  
  colnames(FDCDT)<-c("公司名称","代码","游资偏好度","爆发力","收盘价","涨跌幅","市值","大方向","产业趋势",
                     "产业技术","产品类型","产业类型","区域","板块","行业","上市时间") }


{## 数据获取
  QYFDCstocks<- stocks_names%>%
    filter(industry =="区域地产")%>%
    mutate(
      stock.prices = map(ts_code, 
                         function(.x) get_stock_prices(.x)
      ),
      log.returns  = map(stock.prices, 
                         function(.x) get_log_returns(.x)),
      mean.log.returns = map_dbl(log.returns, ~ mean(.$Log.Returns)),
      sd.log.returns   = map_dbl(log.returns, ~ sd(.$Log.Returns)),
      n.trade.days = map_dbl(stock.prices, nrow)
    )%>%as_tibble()%>%
    unnest(stock.prices)%>%group_by(name)%>%
    mutate(return=(Close-Open)/Open)%>%
    ungroup(name)
  
  
  QYFDCstocks$return_type<-cut(QYFDCstocks$return, breaks=c(-0.1,-0.05,-0.015,0,0.025,0.035,0.08,0.12), 
                               labels =c("大跌","中跌","微跌","小涨","中涨","大涨","游资偏好"))
  df_all$GaiNian<-'区域房地产'
  
  QYFDCDT<-QYFDCstocks%>%
    filter(Date>ymd(Sys.Date()-300))%>%
    select(name,return_type)%>%
    tabyl(name, return_type)%>%
    select(name,大涨,游资偏好)%>%
    arrange(desc(游资偏好))%>%
    left_join(df_all)%>%
    select(name,symbol,游资偏好,close,pct_chg,ShiZhi,GaiNian,大涨,
           CY_FaZhanQS,CY_JiShuXJ,CY_ChanPinGQ,CY_ChanYeType,area,market,industry,Time)
  
  colnames(QYFDCDT)<-c("公司名称","代码","游资偏好度","爆发力","收盘价","涨跌幅","市值","大方向","产业趋势",
                       "产业技术","产品类型","产业类型","区域","板块","行业","上市时间") }


#library(Hmisc)
#library(funModeling)
#plot_nums(DJRDT)
#plot_cats(DJRDT)



{library(officer)
  library(openxlsx)
  # initialize a workbook 
  wb<-createWorkbook()
  #五大重要产业链
  addWorksheet(wb,sheetName="房地产产业链")
  addWorksheet(wb,sheetName="电子商务产业链")
  addWorksheet(wb,sheetName="智能汽车产业链")
  addWorksheet(wb,sheetName="特高压产业链")
  addWorksheet(wb,sheetName="军工产业链")
  addWorksheet(wb,sheetName="实体经济产业")
  addWorksheet(wb,sheetName="区域地产")
  
  #insertImage(wb, "小美女","//Users//wulixin//Desktop//kehu.png", startRow = 10, startCol = 5, width = 6, height = 5)
  # 五大重要产业链 
  writeDataTable(wb,sheet="房地产产业链",x=FDCDT,tableStyle ="TableStyleMedium6",withFilter = openxlsx_getOp("withFilter", TRUE))
  writeDataTable(wb,sheet="电子商务产业链",x=DZSWDT,tableStyle ="TableStyleMedium7",withFilter = openxlsx_getOp("withFilter", TRUE))
  writeDataTable(wb,sheet="智能汽车产业链",x=ZNQCDT,tableStyle ="TableStyleMedium2",withFilter = openxlsx_getOp("withFilter", TRUE))
  writeDataTable(wb,sheet="特高压产业链",x=TGYDT,tableStyle ="TableStyleLight4",withFilter = openxlsx_getOp("withFilter", TRUE))
  writeDataTable(wb,sheet="军工产业链",x=JGDT,tableStyle ="TableStyleMedium6",withFilter = openxlsx_getOp("withFilter", TRUE))
  writeDataTable(wb,sheet="实体经济产业",x=STJJDT,tableStyle ="TableStyleMedium6",withFilter = openxlsx_getOp("withFilter", TRUE))
  writeDataTable(wb,sheet="区域地产",x=QYFDCDT,tableStyle ="TableStyleMedium6",withFilter = openxlsx_getOp("withFilter", TRUE))
  saveWorkbook(wb,"//Users//wulixin//Desktop//2024短线操盘辟邪剑谱之六大产业链.xlsx",overwrite=TRUE)
  openXL("//Users//wulixin//Desktop//2024短线操盘辟邪剑谱之六大产业链.xlsx")}



