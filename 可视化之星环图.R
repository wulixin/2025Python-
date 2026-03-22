
library(ggplot2)

# 示例数据：年份和对应的销售额
data <- data.frame(
  Year = factor(c(2018, 2019, 2020, 2021, 2022)),
  Sales = c(32512, 85301, 481252, 509006, 566308)
)

# 为了突出显示最大值，我们可以添加一个辅助列来标记每年的最大值
data$is_max <- data$Sales == max(data$Sales)


ggplot(data, aes(x = Year, y = Sales, fill = is_max)) +
  geom_bar(stat = "identity", width = 1, color = "white") +  # 创建条形图
  coord_polar(theta = "y") +  # 转换为极坐标，使条形图变为环形图
  scale_fill_manual(values = c("FALSE" = "grey", "TRUE" = "red")) +  # 为最大值设置不同的填充颜色
  theme_void() +  # 移除默认的主题元素，使图表更简洁
  theme(
    legend.position = "none",  # 移除图例
    axis.text.x = element_blank(),  # 移除x轴文本
    axis.ticks.x = element_blank()  # 移除x轴刻度
  ) +
  geom_text(aes(label = Sales), position = position_stack(vjust = 0.5), color = "black", size = 3) +  # 在条形图上方添加销售额标签
  geom_text(aes(label = ifelse(is_max, paste0("Max: ", max(Sales)), ""), hjust = ifelse(is_max, -0.1, 1.1)), color = "red", size = 4)  # 在最大值条形图旁边添加“Max”标签


# 创建一个只包含最大值的子集数据框
max_data <- subset(data, is_max == TRUE)

# 使用原始数据框绘制星环图（不包括“Max”标签）
p <- ggplot(data, aes(x = Year, y = Sales, fill = is_max)) +
  geom_bar(stat = "identity", width = 1, color = "white") +
  coord_polar(theta = "y") +
  scale_fill_manual(values = c("FALSE" = "grey", "TRUE" = "red")) +
  theme_void() +
  theme(
    legend.position = "none",
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  ) +
  geom_text(aes(label = Sales), position = position_stack(vjust = 0.5), color = "black", size = 3)

# 使用最大值数据框在最大值条形图旁边添加“Max”标签

p + geom_text(data = max_data, aes(label = paste0("Max: ", Sales)), position = position_stack(vjust = 0.5), hjust = -0.1, color = "red", size = 4)



library(networkD3)
library(plotly)

# 示例数据
labels <- c("A", "B", "C", "D")
values <- c(10, 20, 30, 40)

# 创建环形图
fig <- plot_ly(
  type = 'pie',
  labels = labels,
  values = values,
  hole = .3,  # 创建一个空心圆
  textinfo = 'label+percent initial',
  marker = list(colors = c('gold', 'mediumturquoise', 'lightcoral', 'lightseagreen'))
) %>%
  layout(
    title = '星环图示例',
    annotations = list(
      x = 0.5,
      y = 0.5,
      text = '中心',
      showarrow = FALSE,
      xref = 'paper',
      yref = 'paper'
    )
  )

# 显示图表
fig

library(echarts4r)
library(ECharts2Shiny)
# 加载echarts4r包
library(echarts4r)

# 示例数据：年份、销售渠道和销售收入
data <- data.frame(
  Year = rep(2018:2022, each = 4), # 假设有5年的数据，每年4个销售渠道
  Channel = rep(c("Online", "Retail", "Wholesale", "Direct"), times = 5),
  Sales = c(120, 80, 150, 50, # 2018年数据
            180, 100, 140, 60, # 2019年数据
            210, 120, 160, 70, # 2020年数据
            230, 130, 170, 80, # 2021年数据
            250, 150, 180, 90) # 2022年数据
)

# 计算每年最大销售收入及其来源
max_sales_per_year <- aggregate(Sales ~ Year, data = data, FUN = max)
max_sales_data <- merge(data, max_sales_per_year, by.x = "Year", by.y = "Year", suffixes = c("", "_Max"))
max_sales_data <- max_sales_data[max_sales_data$Sales == max_sales_data$Sales_Max, ]

# 创建一个列表来存储每年的图表数据
charts <- list()

# 遍历每年数据，创建图表并添加到列表中
for (year in unique(data$Year)) {
  sub_data <- data[data$Year == year, ]
  sub_max_data <- max_sales_data[max_sales_data$Year == year, ]
  
  # 创建柱状图
  bar_chart <- sub_data %>%
    e_charts(Channel) %>%
    e_bar(Sales) %>%
    e_title(paste("Sales by Channel -", year)) %>%
    e_tooltip(trigger = "axis", axis_pointer = list(type = "shadow")) %>%
    e_legend(show = FALSE) %>%
    e_theme("dark")
  
  # 突出显示最大销售收入来源
  bar_chart <- bar_chart %>%
    e_mark_point(
      data = list(
        name = "Max Sales",
        coord = list(list(sub_max_data$Channel, sub_max_data$Sales)),
        itemStyle = list(color = "red", borderWidth = 2, borderColor = "black")
      )
    )
  
  # 添加到图表列表中
  charts[[as.character(year)]] <- bar_chart
}

# 如果只想显示一个图表作为示例（比如2022年的）
charts[["2022"]]

charts

