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

QHYH_Data<-read_excel('//Users//wulixin//Desktop//海北州景区.xlsx',sheet="景区")

str(QHYH_Data)
getColor <- function(QHYH_Data) {
  sapply(QHYH_Data$`游客数量(万)`, function(`游客数量(万)`) {
    if(`游客数量(万)` <= 60) {
      "green"
    } else if(`游客数量(万)`<= 10) {
      "orange"
    } else {
      "red"
    } })
}

icons <- awesomeIcons(
  icon = 'ios-close',
  iconColor = 'lightblue',
  library = 'ion',
  markerColor = getColor(QHYH_Data)
)


leaflet(QHYH_Data) %>%amap()%>% 
  addCircleMarkers(~lng, ~lat, radius = ~`游客数量(万)`, color = ~行政区,popup = ~as.character(行政区), label = ~as.character(行政区))%>%
  addTiles()%>%
  addMarkers(clusterOptions = markerClusterOptions())

leaflet(QHYH_Data) %>%amap()%>% 
  addAwesomeMarkers(~lng, ~lat,icon=icons,popup = ~as.character(行政区), label = ~as.character(行政区))%>%
  addTiles()%>%
  addMarkers(clusterOptions = markerClusterOptions())


leaflet(QHYH_Data) %>%amap()%>% 
  addCircleMarkers(~lng, ~lat, radius = ~`游客数量(万)`,popup = ~as.character(行政区), label = ~as.character(景区名称))%>%
  addTiles('海北州四县生态旅游价值ECV分布')%>%
  addMarkers(clusterOptions = markerClusterOptions())


# 原代码片段（关键部分）  
leaflet(QHYH_Data) %>% 
  amap() %>% 
  addCircleMarkers(~lng, ~lat, 
                   radius = ~`游客数量(万)`, 
                   popup = ~as.character(行政区), 
                   label = ~as.character(景区名称)) %>% 
  addTiles('海北州四县生态旅游价值ECV分布') %>% 
  addMarkers(clusterOptions = markerClusterOptions()) %>% 
  # 新增：配置弹窗自动显示逻辑  
  htmlwidgets::onRender("
    // 获取所有CircleMarkers（需确保leaflet加载完成）
    var markers = L.markerClusterGroup().getLayers();
    markers.forEach(function(marker) {
      // 禁用自动关闭（点击其他元素不关闭当前弹窗）
      marker.bindPopup(marker.options.popup, {autoClose: false});
      // 模拟点击触发弹窗显示
      marker.fire('click');
    });
  ")


library(ggplot2)
library(dplyr)

# ========================
# 1. 定义数据
# ========================
tourism_data <- data.frame(
  景区名称 = c("百里油菜花海", "卓尔山", "祁连草原", "原子城", "金银滩草原", 
           "仙女湾", "鸟岛", "岗什卡雪峰", "阿柔大寺", "青海湖国家级自然保护区", 
           "仙米国家森林公园", "鹅堡古城"),
  游客数量_万 = c(5.28, 10, 30, 89.82, 151.66, 20, 1, 53.5, 30, 301.6, 1, 20),
  人均消费 = c(299, 400, 200, 197, 197, 300, 100, 30, 0, 300, 100, 50),
  行政区 = c("金色门源县", "天境祁连县", "天境祁连县", "河清海晏县", "河清海晏县",
          "藏城刚察县", "藏城刚察县", "金色门源县", "天境祁连县", "河清海晏县",
          "金色门源县", "天境祁连县")
)

# 计算消费总额（万元）
tourism_data$消费总额_万元 <- tourism_data$游客数量_万 * tourism_data$人均消费

# ========================
# 2. 创建气泡图
# ========================
# ========================
# 2. 创建气泡图
# ========================
library(ggcorrplot)
library(corrplot)
library(showtext)
library(plotly)

showtext_auto(enable=TRUE)
font_add('Songti','Songti.ttc')
ggplot(data = tourism_data, 
       aes(x = 游客数量_万, y = 消费总额_万元, size = 游客数量_万, color = 行政区)) +
  geom_point(alpha = 0.8) +  # 气泡
  geom_text(aes(label = 景区名称), vjust = -0.5, hjust = 0.5, size = 3) +  # 标签
  scale_size_continuous(range = c(3, 15), name = "游客数量（万人次）") +  # 连续尺度
  scale_color_brewer(palette = "Set1", name = "行政区") +  # 颜色区分
  labs(x = "游客数量（万人次）", y = "消费总额（万元）") +
  theme_minimal() +
  ggtitle("图4-7 海北州四县生态旅游影响力分析（2024年）") +
  theme(plot.title = element_text(hjust = 0.5, size = 14))



library(raster)
# ========================
# 2. 读取地图背景（需先保存为 map_background.png）
# ========================
# 假设你已将地图保存为 map_background.png
img <- raster("//Users//wulixin//Desktop//map_background.png")

map_img
# 获取图像尺寸
img_width <- ncol(map_img)
img_height <- nrow(map_img)

# 3. 创建坐标系（假设地图范围）
# ========================
# 根据你的地图，大致范围：
x_min <- 100.0
x_max <- 101.8
y_min <- 36.8
y_max <- 37.8

# ========================
# 4. 创建气泡图
# ========================
ggplot(data = tourism_data, 
            aes(x = 游客数量_万, y = 消费总额_万元, size = 游客数量_万, color = 行政区)) +
  # 添加背景图
  annotation_raster(map_img, xmin = x_min, xmax = x_max, ymin = y_min, ymax = y_max) +
  geom_point(alpha = 0.8) +
  geom_text(aes(label = 景区名称), vjust = -0.5, hjust = 0.5, size = 3) +
  scale_size_continuous(range = c(3, 15), name = "游客数量（万人次）") +
  scale_color_brewer(palette = "Set1", name = "行政区") +
  labs(x = "游客数量（万人次）", y = "消费总额（万元）") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 12)
  )


library(ggplot2)
library(ggimage)

# ========================
# 1. 定义数据
# ========================
tourism_data <- data.frame(
  景区名称 = c("百里油菜花海", "卓尔山", "祁连草原", "原子城", "金银滩草原", 
           "仙女湾", "鸟岛", "岗什卡雪峰", "阿柔大寺", "青海湖国家级自然保护区", 
           "仙米国家森林公园", "鹅堡古城"),
  游客数量_万 = c(5.28, 10, 30, 89.82, 151.66, 20, 1, 53.5, 30, 301.6, 1, 20),
  人均消费 = c(299, 400, 200, 197, 197, 300, 100, 30, 0, 300, 100, 50),
  行政区 = c("金色门源县", "天境祁连县", "天境祁连县", "河清海晏县", "河清海晏县",
          "藏城刚察县", "藏城刚察县", "金色门源县", "天境祁连县", "河清海晏县",
          "金色门源县", "天境祁连县")
)

# 计算消费总额（万元）
tourism_data$消费总额_万元 <- tourism_data$游客数量_万 * tourism_data$人均消费


library(png)
img <- image_read("//Users//wulixin//Desktop//map_background.png")
# ========================
# 2. 创建气泡图
# ========================
p <- ggplot(data = tourism_data, 
            aes(x = 游客数量_万, y = 消费总额_万元, size = 游客数量_万, color = 行政区)) +
  # 添加背景图（需先保存为 map_background.png）
  geom_image(aes(image=img)) +
  geom_point(alpha = 0.8) +
  geom_text(aes(label = 景区名称), vjust = -0.5, hjust = 0.5, size = 3) +
  scale_size_continuous(range = c(3, 15), name = "游客数量（万人次）") +
  scale_color_brewer(palette = "Set1", name = "行政区") +
  labs(x = "游客数量（万人次）", y = "消费总额（万元）") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 12)
  )

# ========================
# 3. 显示图形
# ========================


frink <- image_read("//Users//wulixin//Desktop//m2.png")
logo <- image_read("//Users//wulixin//Desktop//m1.png")
img <- c(logo, frink)
img <- image_scale(img, "300x300")
image_info(img)

image_mosaic(img)

image_append(image_scale(img, "x200"))

