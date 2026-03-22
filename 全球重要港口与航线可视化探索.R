#################################################################
#
#    全球重要港口和航线探索
#
################################################################

# 生成港口唯一ID (需先执行)
ports$port_id <- 1:nrow(ports)  # 强制生成整数型标识:ml-citation{ref="3,6" data="citationList"}

# 转换航线端点类型为整数
routes[, c("from", "to")] <- lapply(routes[, c("from", "to")], as.integer)

# 合并港口经纬度到航线数据
route_geo <- routes |>
  merge(ports, by.x = "from", by.y = "port_id") |>  # 起始港信息
  merge(ports, by.x = "to", by.y = "port_id",        # 目的港信息
        suffixes = c(".from", ".to"))

library(ggplot2)
library(geosphere)
library(mapdata)
# 绘制基础中国地图 (需提前加载shp文件)
# 调用新版中国地图数据
china_map <- map_data("world", region = "China") 

# 可视化航线图
ggplot() +
  # 绘制中国地图轮廓
  geom_polygon(data = china_map, aes(x = long, y = lat, group = group),
               fill = "#F0F0F0", color = "grey60")+
  # 绘制航线（颜色映射航班密度）
  geom_segment(data = route_geo,
               aes(x = lon.from, y = lat.from,
                   xend = lon.to, yend = lat.to,
                   color = flight_freq),   # 颜色表示航班密度
               linewidth = 0.3, alpha = 0.7) +
  # 标注核心港口（气泡大小映射吞吐量）
  geom_point(data = ports, 
             aes(x = lon, y = lat, size = throughput),
             color = "#E74C3C", alpha = 0.8) +
  # 美化参数
  scale_color_gradient(low = "#3498DB", high = "#E74C3C") +  # 颜色渐变
  labs(title = "中国主要航线网络与港口分布", 
       color = "航班密度", size = "港口吞吐量") +
  theme_void() +  # 去除坐标轴
  theme(legend.position = "bottom")


library(leaflet)
leaflet(route_geo) |> 
  addTiles() |> 
  addPolylines(lng = ~lon.from, lat = ~lat.from,
               lngend = ~lon.to, latend = ~lat.to)




library(echarts4r)
library(ECharts2Shiny)
#remotes::install_github("ambiorix-web/ambiorix")
#remotes::install_github("cosname/recharts")
library(recharts)

ports <- data.frame(
  name = c("上海", "新加坡", "鹿特丹", "洛杉矶"),
  lon = c(121.48, 103.85, 4.40, -118.24),
  lat = c(31.22, 1.28, 51.92, 34.05)
)

routes <- data.frame(
  from = c("上海", "新加坡"),
  to = c("洛杉矶", "鹿特丹")
)

library(echarts4r)

e_charts() |> 
  e_geo(
    roam = TRUE,  # 允许缩放拖拽
    map = "world",
    itemStyle = list(
      areaColor = "#E5ECF6",  # 地图底色
      borderColor = "#4A798C"
    )
  )


ports |> 
  e_charts(lon) |> 
  e_geo() |> 
  e_scatter_3d(
    lat, 
    coord_system = "geo",
    symbolSize = 8,
    itemStyle = list(color = "#D71345")
  ) |> 
  e_labels(
    formatter = "{@[0]}",  # 显示港口名称
    position = "top",
    color = "#333")


routes |> 
  e_charts() |> 
  e_geo() |> 
  e_lines_3d(
    coords = list(
      c(ports[ports$name == from, c("lon", "lat")]),  # 起点坐标
      c(ports[ports$name == to, c("lon", "lat")])     # 终点坐标
    ),
    lineStyle = list(
      color = "#2A5CA7",
      width = 1,
      curveness = 0.2  # 航线弯曲度
    )
  )
########################完整例子

library(echarts4r)
library(dplyr)

# 1. 准备港口数据（包含经纬度）:ml-citation{ref="2,4" data="citationList"}
ports <- data.frame(
  name = c("上海", "新加坡", "鹿特丹", "洛杉矶", "长崎", "雅加达"),
  lon = c(121.48, 103.85, 4.40, -118.24, 129.87, 106.83),
  lat = c(31.22, 1.28, 51.92, 34.05, 32.75, -6.18)
)

# 2. 准备航线数据（起点-终点）:ml-citation{ref="2,7" data="citationList"}
routes <- data.frame(
  from = c("上海", "新加坡", "洛杉矶"),
  to = c("洛杉矶", "鹿特丹", "长崎")
)

# 3. 生成航线坐标列表（起点+终点经纬度）:ml-citation{ref="8" data="citationList"}
route_coords <- lapply(1:nrow(routes), function(i) {
  from_coord <- ports[ports$name == routes$from[i], c("lon", "lat")] %>% unlist()
  to_coord <- ports[ports$name == routes$to[i], c("lon", "lat")] %>% unlist()
  list(from_coord, to_coord)
})



library(echarts4r)

# 准备数据
ports <- data.frame(
  name = c("上海", "新加坡", "鹿特丹"),
  lon = c(121.48, 103.85, 4.40),
  lat = c(31.22, 1.28, 51.92)
)

# 正确渲染地图与散点
ports |> 
  e_charts(lon) |> 
  e_geo(
    roam = TRUE,
    map = "world",
    itemStyle = list(areaColor = "#F0F8FF", borderColor = "#4A798C")
  ) |> 
  e_scatter_3d(
    lat,
    coord_system = "geo",
    symbolSize = 10,
    itemStyle = list(color = "#D71345"),
    z = 3
  ) |> 
  e_labels(formatter = "{@name}", position = "top")  # 添加标签:ml-citation{ref="8" data="citationList"}


# 查看已安装版本
packageVersion("echarts4r")

# install.packages("remotes")
#remotes::install_github("JohnCoene/echarts4r")



mapData <- data.frame(
  province = c("海东", "海北", "海西", "黑龙江"),
  val1 = c(100, 200, 300, 500), 
  val2 = c(200, 300, 400, 200), 
  val3 = c(1, 2, 3, 5), stringsAsFactors = FALSE
)

## 全国地图
eMap(mapData, namevar = ~province, datavar = ~ val1 + val2)


provinceMapData <- data.frame(
  city = c("茫崖市", "西宁市", "海东市"), value = c(1000, 2000, 3000),
  val2 = c(2000, 3000, 4000), val3 = c(1, 2, 3), stringsAsFactors = FALSE
)
## 省份地图
eMap(provinceMapData, namevar = ~city, datavar = ~ value + val2, region = "青海")



library(leaflet)
library(leaflet.providers)
library(leafletCN)

leaflet() %>% 
  amap()%>% 
  addTiles(attribution = "© 百度地图") %>% 
  setView(lng = 116.40, lat = 39.90, zoom = 10)



#########TREE MAP 
df <- data.frame(
  parent = c("earth", "earth", "earth", "mars", "mars"), 
  child = c("forest", "ocean", "iceberg", "elon", "curiosity"),
  value = ceiling(rnorm(5, 10, 2))
)

df %>% 
  e_charts() %>% 
  e_treemap(parent, child, value)
