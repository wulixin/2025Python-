###########################################################################
#
#                   Top 10 R Packages for EDA:
#
#
############################################################################

library(modeltime)
library(timetk)
#EDA
library(skimr)
library(psych)
library(corrplot)
library(PerformanceAnalytics)
library(GGally)
library(DataExplorer)
library(summarytools)
library(SmartEDA)
library(janitor)
library(inspectdf)

library(readxl)
library(readr)
library(readxl)
library(readr)
library(dplyr)
library(tidyr)
dataZS<-read_excel('//Users//wulixin//Desktop//指数行情.xlsx',sheet="指数行情")

Stocks_ZZ<-read_excel('//Users//wulixin//Desktop//中证股息率与市净率.xls',sheet="个股数据")
colnames(Stocks_ZZ)

YH_GX<-Stocks_ZZ%>%filter(二级行业名称 =="银行")%>%select("证券名称","四级行业名称","个股静态市盈率","个股滚动市盈率","个股市净率","个股股息率")

YH_GX$个股静态市盈率<-as.numeric(YH_GX$个股静态市盈率)
YH_GX$个股滚动市盈率<-as.numeric(YH_GX$个股滚动市盈率)
YH_GX$个股市净率<-as.numeric(YH_GX$个股市净率)
YH_GX$个股股息率<-as.numeric(YH_GX$个股股息率)
####
YH_GX$四级行业名称<-as.factor(YH_GX$四级行业名称)
library(lares)
plot_nums(YH_GX)
#plot_cats(YH_GX)

####
library(DataExplorer)
introduce(YH_GX)

plot_intro(YH_GX)

plot_bar(YH_GX)

plot_prcomp(na.omit(YH_GX), nrow = 2L, ncol = 2L)

plot_correlation(
  YH_GX,
  type = c("all", "discrete", "continuous"),
  maxcat = 20L,
  cor_args = list(),
  geom_text_args = list(),
  title = NULL,
  ggtheme = theme_gray(),
  theme_config = list(legend.position = "bottom", axis.text.x = element_text(angle =
                                                                               90)))
# Load library

library(summarytools)
datatable(descr(YH_GX))
view(dfSummary(YH_GX))

# library(GGally)
ggpairs(YH_GX)

library(inspectdf)
YH_GX%>% group_by(四级行业名称) %>% inspect_num()%>% show_plot() 


library(SmartEDA)
colnames(YH_GX)
target = '证券名称'
categorical_features <- c('四级行业名称') # we can add as many categorical variables
numeircal_features <- c('个股静态市盈率','个股静态市盈率','个股市净率','个股股息率') # we can add as many numerical variables

library(showtext)
showtext_auto(enable=TRUE)
showtext_auto(enable=TRUE)
font_add('Songti','Songti.ttc')
font_families()

ExpTwoPlots(YH_GX, 
                     plot_type = "numeric",
                     iv_variables = numeircal_features,
                     target = NULL,
                     lp_arg_list = list(color = "red"),
                     lp_geom_type = 'density',
                     rp_arg_list = list(fill="orange"),
                     rp_geom_type = 'boxplot',
                     page = c(2,1),
                     theme = "Default")



cat_2 <- ExpTwoPlots(YH_GX, 
                     plot_type = "categorical",
                     iv_variables = categorical_features,
                     target = NULL,
                     lp_arg_list = list(),
                     lp_geom_type = 'donut',
                     rp_arg_list = list(),
                     rp_geom_type = 'pie',
                     page = c(2,1),
                     theme = "Default")
cat_2


library(highcharter)
library(skimr)
skim(YH_GX)

##个股股息率
YH_GX<-YH_GX|>arrange(desc(个股股息率))

hchart(YH_GX,type="column",hcaes(x=证券名称,y=个股股息率),
       ptions3d = list(enabled = TRUE, beta = 15, alpha = 15))%>%
  hc_subtitle(text = "商业银行个股股息率排名",align = "center",style = list(color = "#2b908f", fontWeight = "bold",fontSize = "24px"))%>%
  hc_legend(enabled = TRUE) %>%
  hc_plotOptions(series = list(
    boderWidth = 0,
    dataLabels = list(enabled = TRUE)))%>%
  hc_add_theme(hc_theme_gridlight())%>%
  hc_labels(items = list(
    list(html = "<p>QuandlFinance <b>LIXIN WU ——因为专业所以专注</b><br></p>",
         style = list(left = "150%",top = "150%" )) ) )%>%
  hc_rangeSelector(
    verticalAlign = "center",selected = 4)


library(highcharter)
library(tidyr)
library(dplyr)
library(psych)
##个股市净率
YH_GX<-YH_GX|>arrange(desc(个股市净率))

hchart(YH_GX,type="column",hcaes(x=证券名称,y=个股市净率),
       ptions3d = list(enabled = TRUE, beta = 15, alpha = 15))%>%
  hc_subtitle(text = "商业银行个股市净率排名",align = "center",style = list(color = "#2b908f", fontWeight = "bold",fontSize = "24px"))%>%
  hc_legend(enabled = TRUE) %>%
  hc_plotOptions(series = list(
    boderWidth = 0,
    dataLabels = list(enabled = TRUE)))%>%
  hc_labels(items = list(
    list(html = "<p>QuandlFinance <b>LIXIN WU ——因为专业所以专注</b><br></p>",
         style = list(left = "150%",top = "150%" )) ) )%>%
  hc_rangeSelector(
    verticalAlign = "center",selected = 4)%>%
  hc_add_theme(hc_theme_flat())


##个股动态市盈率
YH_GX$个股滚动市盈率
YH_GX<-YH_GX|>arrange(desc(个股滚动市盈率))

hchart(YH_GX,type="column",hcaes(x=证券名称,y=个股滚动市盈率),
       ptions3d = list(enabled = TRUE, beta = 15, alpha = 15))%>%
  hc_subtitle(text = "商业银行个股滚动市盈率排名",align = "center",style = list(color = "#2b908f", fontWeight = "bold",fontSize = "24px"))%>%
  hc_legend(enabled = TRUE) %>%
  hc_plotOptions(series = list(
    boderWidth = 0,
    dataLabels = list(enabled = TRUE)))%>%
  hc_labels(items = list(
    list(html = "<p>QuandlFinance <b>LIXIN WU ——因为专业所以专注</b><br></p>",
         style = list(left = "150%",top = "150%" )) ) )%>%
  hc_rangeSelector(
    verticalAlign = "center",selected = 4)%>%
  hc_add_theme(hc_theme_sandsignika())
  #hc_add_theme(hc_theme_superheroes())
