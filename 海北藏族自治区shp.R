# 安装必要包
# 
install.packages("gadm")
# install.packages("sf")
# install.packages("dplyr")

library(sf)
library(dplyr)

# 获取中国市级（level 2）行政边界
gadm_url <- "https://geodata.ucdavis.edu/gadm/gadm4.1/json/gadm41_CHN_2.json.zip"
temp_zip <- tempfile(fileext = ".zip")
temp_json <- tempfile(fileext = ".json")

# 下载
download.file(gadm_url, temp_zip)
unzip(temp_zip, exdir = tempdir())
json_file <- list.files(tempdir(), pattern = "*.json", full.names = TRUE)[1]

# 读取
gadm_china <- st_read(json_file)

unique(gadm_china$NL_NAME_2)
# 查找海北州
haibei <- gadm_china %>%
  filter(NL_NAME_2=='海北藏族自治州')

# 显示结果
print(haibei)

# 保存为 Shapefile
st_write(haibei, "//Users//wulixin//Desktop//haibei_boundary.shp", delete_dsn = TRUE)
print("✅ 海北州边界已保存为 haibei_boundary.shp")


library(raster)
library(sf)
library(rgdal)
library(dplyr)

###读取海北州边界（shp）和土地覆被栅格（tif）
# 读取矢量边界
haibei_shp <- st_read("//Users//wulixin//Desktop//haibei_boundary.shp")  # 确保文件存在

# 读取栅格数据（GlobeLand30）
landcover <- raster("//Users//wulixin//Desktop//haibei_ecosystem_rgb.tif")  # 替换为你的路径

# 查看基本信息
print(landcover)
plot(landcover, main = "原始土地覆被")


###2️⃣ 裁剪栅格到海北州范围

# 将 sf 转为 sp（兼容 raster 包）
haibei_sp <- as(haibei_shp, "Spatial")

# 裁剪
haibei_raster <- crop(landcover, haibei_sp)
haibei_cropped <- mask(haibei_raster, haibei_sp)

# 可视化
plot(haibei_cropped, main = "海北州生态系统类型")


### 3️⃣ 重分类为 GEP 所需的生态系统类型 

GlobeLand30 分类说明（部分）： 

10: 耕地
20: 森林
30: 草地
40: 灌丛
50: 水体
60: 湿地
70: 人造地表
80: 裸地
90: 冰川雪地
100: 永久沼泽
110: 海洋

GEP 生态系统类型	对应原始值
农田生态系统	10
森林生态系统	20
草原生态系统	30, 40
水体生态系统	50
湿地生态系统	60, 100
城镇生态系统	70
荒漠生态系统	80
冰川/雪地生态系统	90
海洋生态系统	110（海北州无）

# 定义重分类矩阵
reclass_matrix <- matrix(c(
  10, 1,   # 耕地 → 农田
  20, 2,   # 森林 → 森林
  30, 3,   # 草地 → 草原
  40, 3,   # 灌丛 → 草原
  50, 4,   # 水体 → 水体
  60, 5,   # 湿地 → 湿地
  100, 5,  # 永久沼泽 → 湿地
  70, 6,   # 人造地表 → 城镇
  80, 7,   # 裸地 → 荒漠
  90, 8    # 冰川 → 冰川
), ncol = 2, byrow = TRUE)

# 重分类
ecosystem_raster <- reclassify(haibei_cropped, reclass_matrix, include.lowest = TRUE)

# 设置 NA 值
ecosystem_raster[is.na(ecosystem_raster)] <- 0  # 背景设为0

# 定义颜色
colors <- c("white", "yellow", "darkgreen", "lightgreen", "blue",
            "purple", "brown", "pink", "gray")

# 类型名称
class_labels <- c("0: 背景", "1: 农田", "2: 森林", "3: 草原",
                  "4: 水体", "5: 湿地", "6: 城镇", "7: 荒漠", "8: 冰川")

# 绘制栅格图
plot(ecosystem_raster,
     main = "海北州生态系统类型分布",
     col = colors,
     axes = FALSE,    # 关闭坐标轴（避免干扰）
     box = FALSE)     # 不画框

# 手动添加图例（放在右侧或底部）
legend("topright",   # 图例位置
       legend = class_labels,
       fill = colors,
       bty = "n",     # 不画边框
       cex = 0.8,     # 字体大小
       title = "生态系统类型")

### 4️⃣ 保存为 GeoTIFF

# 保存为标准 .tif
writeRaster(ecosystem_raster,
            filename = "//Users//wulixin//Desktop//haibei_ecosystem_2020.tif",
            format = "GTiff",
            overwrite = TRUE,
            crs = projection(ecosystem_raster))

print("✅ 生态系统类型栅格已保存：haibei_ecosystem_2020.tif")


### 四、可选：统计各类生态系统面积

# 假设你已经运行过：
values <- getValues(ecosystem_raster)
freq_table <- table(values)
pixel_area <- 900  # m² per pixel
area_km2 <- freq_table * pixel_area / 1e6

# 定义所有可能的生态系统类型映射（用于匹配名称）
class_names <- c(
  "0" = "Background",
  "1" = "Cropland",
  "2" = "Forest",
  "3" = "Grassland",
  "4" = "Water",
  "5" = "Wetland",
  "6" = "Urban",
  "7" = "Desert",
  "8" = "Glacier"
)

# 提取实际出现的类别代码（字符型）
codes_present <- names(freq_table)

# 构建结果数据框：只包含实际存在的类别
result_df <- data.frame(
  Code = as.numeric(codes_present),
  Count = as.vector(freq_table),
  Ecosystem_Type = class_names[codes_present],
  Area_km2 = round(as.vector(area_km2), 2),
  stringsAsFactors = FALSE
)

# 过滤掉 Code == 0（背景）
result_df <- result_df[result_df$Code > 0, ]

# 按 Code 排序
result_df <- result_df[order(result_df$Code), ]

# 打印结果
print(result_df, row.names = FALSE)


library(dplyr)

data.frame(
  Code = as.numeric(names(freq_table)),
  Count = as.vector(freq_table),
  Area_km2 = as.vector(area_km2),
  stringsAsFactors = FALSE
) %>%
  mutate(Ecosystem_Type = setNames(c("Background", "Cropland", "Forest", 
                                     "Grassland", "Water", "Wetland", 
                                     "Urban", "Desert", "Glacier"),
                                   c(0:8))[as.character(Code)]) %>%
  filter(Code > 0) %>%
  arrange(Code) %>%
  select(Code, Ecosystem_Type, Area_km2) %>%
  mutate(Area_km2 = round(Area_km2, 2)) %>%
  print(width = Inf)



# 提取像元值（单位：度，需投影后计算真实面积）
values <- getValues(ecosystem_raster)
freq_table <- table(values)

# 像元大小（约 30m × 30m = 900 m²）
pixel_area <- 900  # m²

# 计算各类面积（平方米 → 平方公里）
area_km2 <- freq_table * pixel_area / 1e6

# 输出
data.frame(
  Ecosystem_Type = c("Background", "Cropland", "Forest", "Grassland",
                     "Water", "Wetland", "Urban", "Desert", "Glacier"),
  Code = as.numeric(names(freq_table)),
  Area_km2 = round(area_km2, 2)
) %>% 
  filter(Code > 0) %>%
  print()










