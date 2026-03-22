############################################################
#
#
#         2024年已上市商业银行地区分布图
#
###########################################################

library(highcharter)
mpdta <- download_map_data("https://code.highcharts.com/mapdata/countries/us/us-ca-all.js")
mpdta <- download_map_data("https://code.highcharts.com/mapdata/countries/us/us-ca-all.js",
                           quiet = TRUE
)

mpdta <- download_map_data("https://code.highcharts.com/mapdata/countries/cn/cn-all.js")
str(mpdta, 1)
head(mpdta$crs)
head(mpdta$`hc-transform`)
head(mpdta$features)
head(mpdta$features$properties$name)

cn_map<-get_data_from_map(mpdta)
cn_map$country<-"China"

head(cn_map)  

unique(cn_map$name)

unique(cn_map$`woe-name`)

YH<-df_all%>%filter(industry=='银行')
YH_C<-as.data.frame(table(YH$area))
YH_C$'woe-name'<-c('Shanghai',"Beijing","Sichuan","Shandong","Jiangsu","Henan","Zhejiang","Guangdong","Hunan","Gansu",
                   "Fujian","Guizhou","Chongqing",'Shaanxi')
YH_C

require(dplyr)

hcmap(
  map = "countries/cn/cn-all", data = YH_C,
  joinBy = "woe-name", value = "Freq", name = "上市银行数量",
  download_map_data = TRUE
)%>%
  hc_mapNavigation(
    enabled = TRUE,
    enableMouseWheelZoom = TRUE,
    enableDoubleClickZoom = TRUE
  )%>%
  hc_title(
    text = "2024年已上市 <i>商业银行</i> 地区分布 <b>分布图</b>",
    margin = 50,
    align = "center",
    style = list(color = "#22A884", useHTML = TRUE)
  )


