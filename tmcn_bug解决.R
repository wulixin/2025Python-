

library(tmcn)

#注意日期参数的设置
yesterday1<-str_remove(str_remove(Sys.Date()-3, "-"),"-")
yesterday2<-str_remove(str_remove(Sys.Date()-4, "-"),"-")
yesterday3<-str_remove(str_remove(Sys.Date()-5, "-"),"-")
yesterday4<-str_remove(str_remove(Sys.Date()-6, "-"),"-")

dataprices = pro(api_name="daily",trade_date=today)%>%filter(pct_chg>1)%>%left_join(stocks_names)
dataprices1 <- pro(api_name="daily",trade_date=yesterday1)%>%filter(pct_chg>1)%>%left_join(stocks_names)
dataprices2 <- pro(api_name="daily",trade_date=yesterday2)%>%filter(pct_chg>1)%>%left_join(stocks_names)
dataprices3 <- pro(api_name="daily",trade_date=yesterday3)%>%filter(pct_chg>1)%>%left_join(stocks_names)


dataprices_all<-rbind(dataprices,dataprices1,dataprices2,dataprices3)

demoFreq<-freq(dataprices_all$name)%>%filter(freq>2)

library("d3wordcloud")
d3wordcloud(demoFreq$char, demoFreq$freq, size.scale = "linear")

############################原来的代码

text<-list(dataprices$name,dataprices1$name,dataprices2$name,dataprices3$name)

library(tmcn)
TDM<-createTDM(text, language = "cn")

demoFreq<-createWordFreq(TDM, onlyCN = TRUE, nosymbol = TRUE, stopwords = NULL,
                         useStopDic = FALSE)
demoFreq<-demoFreq%>%filter(freq>2)
library("d3wordcloud")
d3wordcloud(demoFreq$word, demoFreq$freq, size.scale = "linear")


library(lares)
textCloud(demoFreq)

