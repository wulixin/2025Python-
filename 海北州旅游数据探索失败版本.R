library(leaflet)
library(leafletCN)

# ========================
# 1. 假设你的数据框名为 QHYH_Data（确保字段正确）
# ========================
# 结构示例：
# QHYH_Data <- data.frame(
#   区名称 = c("百里油菜花海", "卓尔山", ...),
#   lng = c(101.30, 100.17, ...),
#   lat = c(37.20, 37.30, ...),
#   行政区 = c("金色门源县", "天境祁连县", ...),
#   游客数量(万) = c(5.28, 10, ...),
#   stringsAsFactors = FALSE
# )

# ========================
# 2. 创建弹窗内容（HTML 格式）
# ========================
popup_text <- paste0(
  "<strong>景区名称：</strong>", QHYH_Data$景区名称, "<br/>",
  "<strong>所属县：</strong>", QHYH_Data$行政区, "<br/>",
  "<strong>游客数量：</strong>", round(QHYH_Data$游客数量(万), 2), " 万人次"
)

# ========================
# 3. 计算气泡大小（与游客数量成正比）
# ========================
# 避免过大或过小
size_range <- 8 + (QHYH_Data$游客数量(万) / max(QHYH_Data$游客数量(万))) * 12

# ========================
# 4. 绘制地图
# ========================
m <- leaflet(data = QHYH_Data) %>%
  addTiles() %>% 
  # 添加中国地图（推荐使用 amap 或 cnmaps）
  addAMap(style = "normal") %>%  # 使用高德地图（需联网）
  # 或者使用：addProviderTiles("Gaode.Normal.Map") 
  
  # 添加圆形标记
  addCircleMarkers(
    lng = ~lng,
    lat = ~lat,
    radius = ~size_range,                    # 气泡大小
    fillColor = "red",                       # 填充色
    fillOpacity = 0.7,
    color = "black",                         # 边框
    weight = 1,
    popup = ~popup_text,                     # 弹窗内容
    label = ~paste(景区名称, "(", 游客数量(万), "万)", sep="")  # 悬停标签
  ) %>%
  
  # 可选：添加图例
  addLegend(
    position = "bottomright",
    title = "游客规模",
    colors = rep("red", 5),
    labels = c("小型", "中型", "大型", "超大型"),
    opacity = 0.7
  ) %>%
  
  # 设置初始视图
  fitBounds(~min(lng), ~min(lat), ~max(lng), ~max(lat))

# ========================
# 5. 显示地图
# ========================
m
