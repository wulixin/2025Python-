#########################################################
#
#     商业银行地理位置数据聚类分析可视化
#
##########################################################
library(leaflet)
library(modeltime)
library(timetk)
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
library(dplyr)
library(tidyr)
library(leaflet.providers)
library(leafletCN)
library(skimr)

QHYH_Data<-read_excel('//Users//wulixin//Desktop//青海省银行机构分布图.xlsx',sheet="青海省银行机构")

str(QHYH_Data)
getColor <- function(QHYH_Data) {
  sapply(QHYH_Data$网点数量, function(网点数量) {
    if(网点数量 <= 200) {
      "green"
    } else if(网点数量 <= 8) {
      "orange"
    } else {
      "red"
    } })
}

icons <- awesomeIcons(
  icon = 'ios-close',
  iconColor = 'black',
  library = 'ion',
  markerColor = getColor(QHYH_Data)
)


leaflet(QHYH_Data) %>%amap()%>% 
  addCircleMarkers(~lng, ~lat, radius = ~网点数量, color = ~所属银行,popup = ~as.character(所属银行), label = ~as.character(所属银行))%>%
  addTiles()%>%
  addMarkers(clusterOptions = markerClusterOptions())

leaflet(QHYH_Data) %>%amap()%>% 
  addAwesomeMarkers(~lng, ~lat,icon=icons,popup = ~as.character(所属银行), label = ~as.character(所属银行))%>%
  addTiles()%>%
  addMarkers(clusterOptions = markerClusterOptions())


leaflet(QHYH_Data) %>%amap()%>% 
  addCircleMarkers(~lng, ~lat, radius = ~网点数量,popup = ~as.character(所属银行), label = ~as.character(所属银行))%>%
  addTiles('青海省商业银行机构分布图')%>%
  addMarkers(clusterOptions = markerClusterOptions())



# Show first 20 rows from the `quakes` dataset
leaflet(QHYH_Data)%>%amap()%>%addTiles() %>%
  addMarkers(~lng, ~lat, popup = ~as.character(所属银行), label = ~as.character(所属银行))%>% 
  markerClusterOptions(
    showCoverageOnHover = TRUE,
    zoomToBoundsOnClick = TRUE,
    spiderfyOnMaxZoom = TRUE,
    removeOutsideVisibleBounds = TRUE,
    spiderLegPolylineOptions = list(weight = 1.5, color = "#222", opacity = 0.5),
    freezeAtZoom = FALSE)

QHYHNS_Data<-read_excel('//Users//wulixin//Desktop//青海省银行机构分布图.xlsx',sheet="青海农商银行")

leaflet(QHYHNS_Data) %>%amap()%>% 
  addCircleMarkers(~lng, ~lat, popup = ~as.character(区域), label = ~as.character(分支机构名称))%>%
  addTiles('青海省农村商业银行网点分布图')%>%
  addMarkers(clusterOptions = markerClusterOptions())

str(QHYHNS_Data)

