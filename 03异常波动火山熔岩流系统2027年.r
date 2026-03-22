

library(readxl)
library(openxlsx)
library(lubridate)
library(janitor)

wb<- loadWorkbook("/Users/wulixin/Documents/论文与项目/股价异常波动数据库.xlsx")

# 创业板
stock_SZCYC <- read.xlsx(wb, sheet ='创业板异常波动',colNames = TRUE)
stock_SZCYC$公告日期 <- excel_numeric_to_date(stock_SZCYC$公告日期)
head(stock_SZCYC)

# 深主板A股重组
stock_SZYC <- read.xlsx(wb, sheet ='深主板A股异常波动',colNames = TRUE)
stock_SZYC$代码<-sprintf("%06d", as.numeric(stock_SZYC$代码))
stock_SZYC$公告日期 <- excel_numeric_to_date(stock_SZYC$公告日期)
head(stock_SZYC)

# 北交所A股
stock_BJYC <- read.xlsx(wb, sheet ='北交所异常波动',colNames = TRUE)
stock_BJYC$公告日期 <- excel_numeric_to_date(stock_BJYC$公告日期)
head(stock_BJYC)

# 沪市A股
stock_HSYC<- read.xlsx(wb, sheet ='沪市A股异常波动',colNames = TRUE)
stock_HSYC$公告日期 <- excel_numeric_to_date(stock_HSYC$公告日期)
head(stock_HSYC)

library(dplyr)
stock_GGYC<-rbind(stock_SZYC,stock_SZCYC,stock_HSYC,stock_BJYC)%>%select(-序)
summary(stock_GGYC)

## 2023年1月1日到2025年11月11日9467条关于A股上市公司重组的公告

stock_GGYC<-stock_GGYC%>%mutate(年份=year(公告日期),月份=month(公告日期))

head(stock_GGYC)

library(dplyr)
library(ggplot2)

# 1. 数据清洗：确保代码为字符，日期为Date
stock_GGYC <- stock_GGYC %>%
  mutate(
    代码 = as.character(代码),
    公告日期 = as.Date(公告日期),
    年份 = format(公告日期, "%Y")
  )




annual_count<-stock_GGYC %>%
  group_by(年份) %>%
  summarise(
    公告总数 = n(),
    公司数量 = n_distinct(代码),
    平均每家公司公告数 = round(公告总数 / 公司数量, 2),
    .groups = "drop"
  )

# 3. 查看结果

# 每年上市公司数量
library(showtext)
library(plotly)

showtext_auto(enable=TRUE)
font_add('Songti','Songti.ttc')
library(ggplot2)
library(scales)
library(dplyr)

# 过滤掉年份为 NA 的行
annual_count_clean <- annual_count %>%
  filter(!is.na(年份))

# 然后用 clean 数据绘图（使用您之前的优化代码）
ggplot(annual_count_clean, aes(x = factor(年份), y = 公司数量)) +
  geom_col(
    width = 0.65,
    fill = "#2E5984",
    color = "white",
    size = 1,
    alpha = 0.95
  ) +
  geom_text(
    aes(label = 公司数量),
    vjust = -0.6,
    size = 4.2,
    fontface = "bold",
    color = "#2E5984"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12)), labels = comma) +
  labs(
    title = "2023–2025年要约收购公司数量趋势",
    subtitle = "统计口径：同一公司在当年仅计1次\n数据来源：A股上市公司公告",
    x = "年份",
    y = "参与并购重组的公司数量（家）",
    caption = "注：数据截至2025年11月11日"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16, color = "#2C3E50"),
    plot.subtitle = element_text(hjust = 0.5, size = 10, color = "gray40", margin = margin(b = 10)),
    plot.caption = element_text(size = 8, color = "gray60", hjust = 1),
    axis.title.x = element_text(face = "bold", margin = margin(t = 10)),
    axis.title.y = element_text(face = "bold", margin = margin(r = 10)),
    panel.grid.major.y = element_line(color = "gray90", size = 0.3),
    panel.background = element_rect(fill = "white", color = NA),
    panel.border = element_rect(fill = NA, color = "gray85", size = 0.5),
    axis.line.y = element_blank()
  )


Stocks_ZZ<-read_excel('//Users//wulixin//Downloads//csi20260130.xls',sheet="个股数据")
Stocks_C<-Stocks_ZZ%>%select("证券代码","证券名称","一级行业名称","三级行业名称","四级行业名称")            
colnames(Stocks_C)<-c("代码","name","industry_1","industry_3","industry_4")

stocks_HY<-stock_GGYC%>%left_join(Stocks_C)

industry_count<-stocks_HY %>%
  group_by(年份,industry_4) %>%
  summarise(
    公告总数 = n(),
    公司数量 = n_distinct(代码),
    平均每家公司公告数 = round(公告总数 / 公司数量, 2),
    .groups = "drop"
  )

industry_count
## 查看2023年，2024年，2025年重组行业排名靠前的行业
# 全局 Top 10 行业（2023-2025 总和）
top10_industries <- industry_count %>%
  filter(年份 %in% c(2024,2025)) %>%
  group_by(industry_4) %>%
  summarise(total = sum(公司数量)) %>%
  slice_max(total, n = 10) %>%
  pull(industry_4)

library(forcats)

# 筛选这些行业在各年的数据
top10_data <- industry_count %>%
  filter(
    年份 %in% c(2024,2025),
    industry_4 %in% top10_industries
  ) %>%
  # 按行业总数量排序 y 轴
  mutate(industry_4 = fct_reorder(industry_4, 公司数量, .desc = TRUE, .fun = sum))

# 绘图（同上，换数据源）
ggplot(top10_data, aes(x = 公司数量, y = industry_4, fill = industry_4)) +
  geom_col(alpha = 0.8) +
  facet_grid(年份 ~ .) +
  scale_fill_brewer(palette = "Dark2") +
  theme_minimal() +
  labs(x = "公司数量", y = "行业", title = "2024–2025年异常波动排名Top 10的行业")


## 统计每个公司的异常次数



stocks_HY<-stock_GGYC%>%left_join(Stocks_C)
colnames(stocks_HY)

company_count<-stocks_HY %>%
  group_by(name) %>%
  summarise(
     异常波动次数 = n(),
    .groups = "drop")

head(company_count)

stocks_YCALL<-stocks_HY%>%left_join(company_count)


####2024-5-05 ST股票研究

df_all<-dataprices%>%
  left_join(stocks_names)%>%
  left_join(stocks_YCALL)

#df_all<-df_all%>%left_join(Stocks_C)

##########################   发现感兴趣的细分行业赛道
df_all$ShiZhi<-cut(df_all$amount,breaks=quantile(df_all$amount),
                   labels=c("迷你盘","小盘股","中盘股","大盘股"))

df_all$异常波动次数 <- replace(df_all$异常波动次数, is.na(df_all$异常波动次数), 0)
summary(df_all$异常波动次数)

# 手动设定断点（根据数据特征 + 实战意义）
breaks_vec <- c(-Inf, 1, 2, 5, 10, Inf)  # 注意：left-closed, right-open by default
labels_vec <- c(
  "休眠火山",     # 0次：从未异常波动
  "初现苗头，游资试盘,小火山",       # 1~2次：初现苗头，游资试盘
  "共识形成，主升浪中段,活跃火山",     # 3~5次：共识形成，主升浪中段
  "监管失效，情绪高潮,持续喷发",     # 6~10次：监管失效，情绪高潮
  "极端共识，高风险高回报,超级熔岩流"    # >10次：极端共识，高风险高回报（即您的“超级大鱼尾”）
)

df_all$Pianhao <- cut(
  df_all$异常波动次数, 
  breaks = breaks_vec,
  labels = labels_vec,
  include.lowest = TRUE,  # 确保0被包含进"休眠火山"
  right = FALSE           # [a, b) 区间，避免边界歧义
)

# 查看各档频数
table(df_all$Pianhao, useNA = "ifany")

#================================================================================
#
#                    每日资金流向描述
#
#===============================================================================

cxcount3<-as.data.frame(df_all%>%filter(pct_chg>3)%>%count(industry_3)%>%arrange(desc(n)))
cxcount3$industry_3<-as.factor(cxcount3$industry_3)

cxcount3$n<-as.numeric(cxcount3$n)

cxcount3<-cxcount3%>%filter(n>6)

cxcount4<-as.data.frame(df_all%>%filter(pct_chg>3)%>%count(ShiZhi))
cxcount4$pecent<-(cxcount4$n/sum(cxcount4$n))

highchart() %>% 
  hc_add_series(cxcount3, "column",
                hcaes(x = industry_3,y = n), name = "主力流入细分行业") %>%
  hc_add_series(cxcount4,"pie",
                hcaes(name = ShiZhi,y = pecent), name = "资金偏好公司特征") %>%
  # Options for each type of series
  hc_plotOptions(
    series = list(showInLegend = TRUE,pointFormat = "{point.y}",colorByPoint = TRUE),
    pie = list(center = c('70%', '25%'),size = 200,dataLabels = list(enabled = TRUE) )  ) %>%
  # Axis
  hc_yAxis(title = list(text = "涨幅超过3%的公司数量"),labels = list(format = "{value}") ) %>% 
  hc_xAxis( categories = cxcount3$industry_3) %>%
  hc_plotOptions(series = list(boderWidth = 0,dataLabels = list(enabled = TRUE))) %>%
  # Titles, subtitle, caption and credits
  hc_title(text = "羊群战略——板块维度+中小盘维度") %>% 
  hc_subtitle(text =  "发现羊群最新动态,把握群体共性与个体差异性") %>%
  hc_caption(text = "行为金融学派</br>武利鑫————首战即决战，一战定乾坤，专注于为大资金干大战定天下") %>% 
  hc_credits(enabled = TRUE, text = "来自QuandlChina",
             href = "https://wulixin.github.io//QuandlFinance//home.html",style = list(fontSize = "12px") ) %>% 
  hc_size( height = 600)%>%
  hc_add_theme(hc_theme_sandsignika())


#================================================================================
#
#                        细分到第四级行业
#
#================================================================================

df_all$ShiZhi<-cut(df_all$amount,breaks=quantile(df_all$amount),
                   labels=c("迷你盘","小盘股","中盘股","大盘股"))
### 统计数据    可以使用的第一个大图   

cxcount3<-as.data.frame(df_all%>%filter(pct_chg>3)%>%count(industry_4)%>%arrange(desc(n)))
cxcount3$industry_4<-as.factor(cxcount3$industry_4)

cxcount3$n<-as.numeric(cxcount3$n)

cxcount3<-cxcount3%>%filter(n>6)

cxcount4<-as.data.frame(df_all%>%filter(pct_chg>3)%>%count(ShiZhi))
cxcount4$pecent<-(cxcount4$n/sum(cxcount4$n))

highchart() %>% 
  hc_add_series(cxcount3, "column",
                hcaes(x = industry_4,y = n), name = "主力流入细分行业") %>%
  hc_add_series(cxcount4,"pie",
                hcaes(name = ShiZhi,y = pecent), name = "资金偏好公司特征") %>%
  # Options for each type of series
  hc_plotOptions(
    series = list(showInLegend = TRUE,pointFormat = "{point.y}",colorByPoint = TRUE),
    pie = list(center = c('70%', '25%'),size = 200,dataLabels = list(enabled = TRUE) )  ) %>%
  # Axis
  hc_yAxis(title = list(text = "涨幅超过3%的公司数量"),labels = list(format = "{value}") ) %>% 
  hc_xAxis( categories = cxcount3$industry_4) %>%
  hc_plotOptions(series = list(boderWidth = 0,dataLabels = list(enabled = TRUE))) %>%
  # Titles, subtitle, caption and credits
  hc_title(text = "羊群战略——板块维度+中小盘维度") %>% 
  hc_subtitle(text =  "发现羊群最新动态,把握群体共性与个体差异性") %>%
  hc_caption(text = "行为金融学</br>武利鑫————首战即决战，一战定乾坤，专注于为大资金干大战定天下") %>% 
  hc_credits(enabled = TRUE, text = "来自QuandlChina",
             href = "https://wulixin.github.io//QuandlFinance//home.html",style = list(fontSize = "12px") ) %>% 
  hc_size( height = 600)%>%
  hc_add_theme(hc_theme_sandsignika())

##########################发现感兴趣的细分四级行业
##########THEME主题背景的设定
lvl_opts <-  list(
  list(
    level = 1,
    borderWidth = 2,
    borderColor = "brown",
    dataLabels = list(
      enabled = TRUE,
      align = "left",
      verticalAlign = "top",
      style = list(
        fontSize = "20px", 
        textOutline = FALSE,
        color = "red",
        fontWeight = "bold"
      )
    )
  ),
  list(
    level = 2,
    borderWidth = 2,
    borderColor = "white",
    colorVariation = list(key = "brightness", to = 0.250),
    dataLabels = list(enabled = TRUE,align = "right",
                      verticalAlign = "bottom",
                      style = list(fontSize = "15px",
                                   textOutline = FALSE, 
                                   color = "red", 
                                   fontWeight = "blod")
    )
  ),
  list(
    level = 3,
    borderWidth = 2,
    borderColor = "brown",
    colorVariation = list(key = "brightness", to = 0.50),
    dataLabels = list(enabled = TRUE,
                      style = list(fontSize = "12px",
                                   textOutline = FALSE, 
                                   color = "white", 
                                   fontWeight = "normal")
    )
  )
)


library(viridis)
library(viridisLite)
library(janitor)
library(lares)
library(lubridate)
#时间变量的生成
df_all$list_date<-ymd(df_all$list_date)
df_all$year<-year(df_all$list_date)
df_all$mon<-as.factor(paste('上市月份',month(df_all$list_date),seq=''))



####### 上市时间分组  年+月分组  

df_all$Time<-as.numeric(today()-df_all$list_date)

df_all$Timegroup = as.factor(paste('上市时间区间',cut(df_all$Time, c(0, 15, 75, 300,700)),seq=''))


#===============================================================================
#
#                产业资本偏好----市值
#
#===============================================================================


treemap_data1 <- df_all%>%
  filter(异常波动次数 > 0)%>%
  mutate(category = gsub(" ", "-",Pianhao),
         subcategory = gsub(" ", "-",ShiZhi),
         ratio=as.numeric(pct_chg),
         Volume=as.numeric(vol)) %>%
  select(category, subcategory,name,Volume,ratio)

pkmn_min <- treemap_data1 %>% 
  select(category,subcategory,name) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "上市时间区间", subcategory))) %>%
  mutate(val = 1)

cols <- pkmn_min %>% 
  count(category,subcategory, sort = TRUE) %>% 
  pull(subcategory) %>% 
  unique()

library(dplyr)

hchart(
  data_to_hierarchical(treemap_data1,c("category","subcategory","name"), size=Volume, 
                       colors =rev(viridis(8))),type = "treemap",allowDrillToNode = TRUE,
  tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "火山熔岩流策略：监管火光中精准捕捉共识加速度!",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "40px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 750,width = 1350) 

#===============================================================================
#
#                    图形三  行业——偏好
#
#===============================================================================

df_all$ShiZhi<-cut(df_all$amount,breaks=quantile(df_all$amount),
                   labels=c("迷你盘","小盘股","中盘股","大盘股"))

treemap_data2 <- df_all%>%
  filter(异常波动次数 >0 )%>%
  mutate(category = gsub(" ", "-",Pianhao),
         subcategory = gsub(" ", "-",industry_4),
         ratio=as.numeric(pct_chg),
         Volume=as.numeric(vol)) %>%
  select(category, subcategory,name,Volume,ratio)

pkmn_min <- treemap_data2 %>% 
  select(category,subcategory,name) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "市值规模", subcategory))) %>%
  mutate(val = 1)

hchart(
  data_to_hierarchical(treemap_data2,c("category","subcategory","name"), size=ratio, 
                       colors =rev(viridis(8))),type = "treemap",allowDrillToNode = TRUE,
  tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "天网作战系统火山熔岩流策略：监管火光中精准捕捉共识加速度!",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "40px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 750,width = 1350)%>%
  hc_add_theme(hc_theme_ft())

#===============================================================================
#
#              图三：地理维度---偏好
#
#===============================================================================

treemap_data4 <- df_all%>%
  filter(异常波动次数>0)%>%
  mutate(category = gsub(" ", "-",Pianhao),
         subcategory = gsub(" ", "-",area),
         ratio=as.numeric(pct_chg),
         Volume=as.numeric(vol)) %>%
  select(category, subcategory,name,Volume,ratio)

pkmn_min <- treemap_data4 %>% 
  select(category,subcategory,name) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "行业", subcategory))) %>%
  mutate(val = 1)


hchart(
  data_to_hierarchical(treemap_data4,c("category","subcategory","name"), 
                       size=Volume, colors =rev(viridis(12))),type = "treemap",
  allowDrillToNode = TRUE,tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "天网作战系统火山熔岩流策略：监管火光中精准捕捉共识加速度!",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "40px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 750,width = 1350)


#===============================================================================
# 
#                          板块视角------PianHao
#
#===============================================================================

treemap_data5 <- df_all%>%
  filter(异常波动次数>0)%>%
  mutate(category = gsub(" ", "-",Pianhao),
         subcategory = gsub(" ", "-",market),
         ratio=as.numeric(pct_chg),
         Volume=as.numeric(vol)) %>%
  select(category, subcategory,name,Volume,ratio)

pkmn_min <- treemap_data5 %>% 
  select(category,subcategory,name) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "行业", subcategory))) %>%
  mutate(val = 1)


hchart(
  data_to_hierarchical(treemap_data5,c("category","subcategory","name"), 
                       size=Volume, colors =rev(viridis(12))),type = "treemap",
  allowDrillToNode = TRUE,tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "天网作战系统火山熔岩流策略：监管火光中精准捕捉共识加速度!",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "40px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 750,width = 1350)


#===========================================================
#
#          QuandlFinance Agent 全新数据标签
#
#===========================================================

df_GGBQ<-df_all%>%select("ts_code","name","trade_date","close", "area","market","industry_4","ShiZhi","异常波动次数","Pianhao")
head(df_GGBQ)

library(stringr)
library(dplyr)


df_GGBQF <- df_GGBQ %>%
  # 第一步：清洗 + 生成描述映射
  mutate(
    industry_clean = ifelse(is.na(industry_4), "未分类行业", industry_4),
    Pianhao_desc = case_when(
      grepl("休眠火山", Pianhao) ~ "市场关注度低，股价平稳运行，暂无显著资金博弈迹象。",
      grepl("初现苗头，游资试盘,小火山", Pianhao) ~ "初现资金试盘迹象，游资短期博弈活跃，需关注后续是否形成持续共识。",
      grepl("共识形成，主升浪中段,活跃火山", Pianhao) ~ "已成为板块情绪锚点，主升浪中段特征明显，资金接力意愿较强。",
      grepl("监管失效，情绪高潮,持续喷发", Pianhao) ~ "监管警示已显失效，市场情绪高度亢奋，进入高风险高弹性阶段。",
      grepl("极端共识，高风险高回报,超级熔岩流", Pianhao) ~ "极端共识标的，反复异动反映深度筹码交换，宜用动态止盈严控风险。",
      TRUE ~ "状态待评估。"
    )
  ) %>%
  # 第二步：用已存在的字段拼接文本
  mutate(
    profile_text = str_glue(
      "{name}（{ts_code}）是一家位于{area}的{market}市场{industry_clean}公司，",
      "属于{ShiZhi}规模。过去一年内共触发{异常波动次数}次交易所异常波动公告，",
      "被归类为【{Pianhao}】级别标的——{Pianhao_desc}"
    ) %>%
      str_squish()  # 去除多余空格
  ) %>%
  # 清理中间变量（可选）
  select(-industry_clean, -Pianhao_desc)

# 查看前3行结果
df_GGBQF<-df_GGBQF %>%
  select(name, ts_code, 异常波动次数, Pianhao, profile_text) %>%
  rename(游资偏好度= 异常波动次数,客观描述=profile_text)

df_GGBQF<-df_GGBQF%>%filter(游资偏好度>2)
head(df_GGBQF)
unique_df_GGBQF <- unique(df_GGBQF)
print(unique_df_GGBQF)
head(unique_df_GGBQF)

# 去除所有列都相同的重复行
#distinct_data <- data %>% distinct()
#print(distinct_data)

write.csv(unique_df_GGBQF,"//Users//wulixin//Downloads//2027年个股异常波动标签画像.csv")

write.table(unique_df_GGBQF, "/Users/wulixin/Desktop/2027年个股异常波动标签画像.txt", 
            sep = "\t", 
            row.names = FALSE, 
            quote = FALSE, 
            fileEncoding = "UTF-8")

print("✅ 已保存为 TXT")


#################################################
#
#       短线操盘赚钱效应与波动率
#
##################################################
dataprices = pro(api_name="daily",trade_date=today)%>%left_join(stocks_names)

dataprices1 <- pro(api_name="daily",trade_date=yesterday1)%>%left_join(stocks_names)
dataprices2 <- pro(api_name="daily",trade_date=yesterday2)%>%left_join(stocks_names)
dataprices3 <- pro(api_name="daily",trade_date=yesterday3)%>%left_join(stocks_names)
dataprices4 <- pro(api_name="daily",trade_date=yesterday4)%>%left_join(stocks_names)
dataprices5 <- pro(api_name="daily",trade_date=yesterday5)%>%left_join(stocks_names)
dataprices6 <- pro(api_name="daily",trade_date=yesterday6)%>%left_join(stocks_names)

dataprices_all<-rbind(dataprices4,dataprices1,dataprices2,dataprices3,dataprices,dataprices5,dataprices6)

library(dplyr)
library(zoo)  
stocks_BDL <- dataprices_all %>%
  mutate(
    daily_range_pct = ifelse(low == 0, NA_real_, (high - low) / low * 100)
  )

##### 第一个级别

count_1<-stocks_BDL%>%
  select(name,close,pct_chg,daily_range_pct)%>%
  mutate(abs_change=abs(pct_chg))%>%
  filter(abs_change>5)

count_1_HY<-as.data.frame(table(count_1$name))%>%filter(Freq>3)%>%unique()

count_1_HY%>%arrange(desc(Freq))%>%top_n(10)
colnames(count_1_HY)<-c("name",'爆发力指数')
df_today1<-dataprices%>%inner_join(count_1_HY)

df_today1$HY<-'近期很活跃'



######  第二个级别

count_2<-stocks_BDL%>%
  select(name,close,pct_chg,daily_range_pct)%>%
  mutate(abs_change=abs(pct_chg))%>%
  filter(abs_change>3 & abs_change<5)

count_2_HY<-as.data.frame(table(count_2$name))%>%filter(Freq>3)

count_2_HY%>%arrange(desc(Freq))%>%top_n(10)

colnames(count_2_HY)<-c("name",'爆发力指数')
df_today2<-dataprices%>%inner_join(count_2_HY)

df_today2$HY<-'近期蓄势待发'

######  第三个级别

count_3<-stocks_BDL%>%
  select(name,close,pct_chg,daily_range_pct)%>%
  mutate(abs_change=abs(pct_chg))%>%
  filter(abs_change>1.28 & abs_change<3)

count_3_HY<-as.data.frame(table(count_3$name))%>%filter(Freq>3)

count_3_HY%>%arrange(desc(Freq))%>%top_n(10)

colnames(count_3_HY)<-c("name",'爆发力指数')
df_today3<-dataprices%>%inner_join(count_3_HY)

df_today3$HY<-'近期没有上涨'

######  第四个级别

count_4<-stocks_BDL%>%
  select(name,close,pct_chg,daily_range_pct)%>%
  mutate(abs_change=abs(pct_chg))%>%
  filter(abs_change>0.1 & abs_change<1.28)

count_4_HY<-as.data.frame(table(count_4$name))%>%filter(Freq>3)

count_4_HY%>%arrange(desc(Freq))%>%top_n(10)

colnames(count_4_HY)<-c("name",'爆发力指数')
df_today4<-dataprices%>%inner_join(count_4_HY)

df_today4$HY<-'持续横有多长'

df_today<-rbind(df_today1,df_today2,df_today3,df_today4)

df_HY_all<-df_today%>%
  left_join(stocks_names)%>%
  left_join(Stocks_C)

df_HY_data<-df_HY_all%>%
  mutate("近7个交易日表现"=paste(ymd(trade_date),'近七个交易日',HY,'爆发力',爆发力指数,'颗星',area))%>%
  select(name,ts_code,open,close,high,low,vol,amount,act_ent_type,"近7个交易日表现",industry_4,market)
head(df_HY_data)


stocks_XHS<-df_GGBQF%>%inner_join(df_HY_data)
head(stocks_XHS)
unique(stocks_XHS$name)
