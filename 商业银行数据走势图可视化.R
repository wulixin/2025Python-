

library(tvthemes)
library(lubridate)
library(forcats) 
china_stocks %>%
  unnest(stock.prices)%>%
  arrange(desc(Date))%>%
  ggplot(aes(x=desc(Date),y=as.numeric(Close)),color=name)+
  geom_line()+
  facet_wrap(~name,ncol=3,scales = "free_y")+
  labs(x="日期",y="价格",title="综合性商业银行走势图")+
  theme_hildaDay(ticks = TRUE,
                 legend.position = "none")

china_stocks %>%
  unnest(stock.prices)%>%
  arrange(desc(Date))%>%
  ggplot(aes(x=desc(Date),y=as.numeric(Close)),color=name)+
  geom_line()+
  facet_wrap(~name,ncol=5,scales = "free_y")+
  labs(x="日期",y="价格",title="区域性商业银行走势图")+
  theme_hildaDay(ticks = TRUE,
                 legend.position = "none")

library(ggplot2)
library(cowplot)
library(plotly)
library(patchwork)

china_stocks %>%
  unnest(stock.prices)%>%
  #filter(industry_4=="综合性银行")%>%
  select(Date,Close,name)%>%
  group_by(name) %>%
  do(p = plot_ly(., x = ~desc(ymd(Date)), y = ~Close,name=~name)%>%
       add_lines) %>%
  subplot(nrows =3,shareX = FALSE)%>%
  layout(title = "天网作战系统之全局走势图")
??subplot

china_stocks %>%
  unnest(stock.prices)%>%
  filter(industry_4=="综合性银行")%>%
  select(Date,Close,name)%>%
  group_by(name) %>%
  do(p = plot_ly(., x = ~desc(ymd(Date)), y = ~Close,name=~name)%>%
       add_lines) %>%
  subplot(nrows =7, shareX = TRUE)%>%
  layout(title = "天网作战系统之全局走势图")


library(showtext)
showtext_auto(enable=TRUE)
china_stocks %>%
  unnest(stock.prices)%>%
  select(Date,Volume,name)%>%
  #filter(name %in% anoma_namedata$公司)%>%
  group_by(name) %>%
  plot_anomaly_diagnostics(Date, Volume,
                           .message = FALSE,
                           .facet_ncol = 3,
                           .ribbon_alpha = 0.25,
                           .interactive = FALSE)


