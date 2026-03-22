
##########################################################
#
#                 斑马智能持仓系统设置
#
##########################################################

##########
#
# 一  指数关口去整 
# 3100点 ，3200点，3300点，3400点
# 2600点，2700点，2800点，2900点
#不同类型的指数数据纵览表


# 二 最近五个交易日的每日下跌股票数量

# 时间设置，下跌股票数量，
# 有两天下跌超过4000家进行预警，有1天下跌超过
library(tidyr)
library(dplyr)
library(readxl)

ceiling(1.5)
floor(1.5)

todayHq<-read_excel('//Users//wulixin//Desktop//每日板块信息.xlsx',sheet="指数表现")

todayHq$压力位<-ceiling(todayHq$收盘/100)*100
todayHq$支撑位<-floor(todayHq$收盘/100)*100
todayHq$压力位
  
SzSignal<-todayHq%>%filter(指数名称 == '上证指数')%>%select(压力位,支撑位)

subtitle<-ifelse(SzSignal$压力位>=3300,"持仓策略:请四分之一仓位操作",
                 ifelse(SzSignal$压力位>=3200,"持仓策略:请三分之一仓位操作,连续突破不了一定要减仓锁定收益",
                        ifelse(SzSignal$压力位>=3100,"风险警示:特别注意上方有压力,请二分之一仓位操作",
                               ifelse(SzSignal$压力位>=3000,"持仓策略:请三分之二仓位操作",
                                      ifelse(SzSignal$压力位>=2900,"持仓策略:请四分三仓位操作",
                     ifelse(SzSignal$压力位>=2800,"持仓策略:请满仓仓位操作","狭路相逢勇者胜!"))))))


subtitle

###########建立整数关口持仓提醒


###########建立成交量与赚钱效应为核心的投资策略

#注意日期参数的设置
yesterday1<-str_remove(str_remove(Sys.Date()-3, "-"),"-")
yesterday2<-str_remove(str_remove(Sys.Date()-4, "-"),"-")
yesterday3<-str_remove(str_remove(Sys.Date()-5, "-"),"-")
yesterday4<-str_remove(str_remove(Sys.Date()-6, "-"),"-")

dataprices = pro(api_name="daily",trade_date=today)%>%filter(pct_chg>1)%>%left_join(stocks_names)
dataprices1 <- pro(api_name="daily",trade_date=yesterday1)%>%filter(pct_chg>1)%>%left_join(stocks_names)
dataprices2 <- pro(api_name="daily",trade_date=yesterday2)%>%filter(pct_chg>1)%>%left_join(stocks_names)
dataprices3 <- pro(api_name="daily",trade_date=yesterday3)%>%filter(pct_chg>1)%>%left_join(stocks_names)


text<-list(dataprices$name,dataprices1$name,dataprices2$name,dataprices3$name)





head(todayHq)
dznum<-dataprices%>%tabyl(pct_type)%>%
  filter(pct_type %in% c("小涨","中涨","大涨"))%>%
  select(n)%>%
  sum()

subtitle1<-ifelse(dznum>2500,"投资策略：近期大盘形势很好,放手操作||智能持仓提醒：提高仓位，80%~100%仓位！",
                  ifelse(dznum>2000,"投资策略：大盘进入震荡,指数存在回调需求,投资风格切换,谨慎操作||智能持仓提醒：提高仓位，50%~60%仓位！",
                         ifelse(dznum>1000,"投资策略：大盘形势转差,降低频繁操作,上方存在压力,空头处于强势！ ||智能持仓提醒：控制仓位，50%仓位！",                                     ifelse(dznum>500,"投资策略：投资情绪低迷,赚钱效应差||智能持仓提醒：控制仓位，20%~50%仓位！","投资策略：极端行情,大盘超跌,个股超跌,注意做好空仓！伺机逐步低吸！"))))

library(DT)
datatable(todayHq,caption = '指数表现:重点关注成交量变化,累计涨幅',
          filter = 'top',extensions = 'Buttons', options = list(pageLength = 8, 
                                                                autoWidth = TRUE,dom = 'Bfrtip',buttons = c('copy', 'csv', 'excel', 'pdf', 'print')))|>
  formatStyle('日涨跌幅（%）',color = styleInterval(c(-0.02,0), c('green', 'blue', 'red')),
              fontWeight = styleInterval(12.5, c('normal', 'bold')))|>
  formatStyle('成交额较昨日增减（%）',color = styleInterval(c(-5,2), c('green', 'blue', 'red')),
              fontWeight = styleInterval(12.5, c('normal', 'bold')))|>
  formatStyle('今年以来涨跌幅（%）',color = styleInterval(c(-1,2), c('green', 'blue', 'red')),
              fontWeight = styleInterval(12.5, c('normal', 'bold')))|>
  formatStyle('收盘',  color = 'red', backgroundColor = 'pink', fontWeight = 'bold')|>
  formatStyle('指数名称',  color = 'red', backgroundColor = 'orange', fontWeight = 'bold')|>
  formatStyle('指数代码',  color = 'black', backgroundColor = 'lightblue', fontWeight = 'bold')|>
  formatStyle('今年以来涨跌',background = styleColorBar(todayHq$今年以来涨跌, 'steelblue'),backgroundSize = '1 800',backgroundRepeat = 'no-repeat',backgroundPosition = 'center')




library(flexdashboard)

library(exprAnalysis)


# install package from github
install.packages("devtools")
library(devtools)

# either the latest stable release that passed TRAVIS CI check
devtools::install_github("ShirinG/exprAnalysis", build_vignettes=TRUE, ref = "stable.version0.1.0")

# or the development version
devtools::install_github("ShirinG/exprAnalysis", build_vignettes=TRUE, ref = "master")


## CRAN VERSION
install.packages("Robyn")

library(Robyn)


