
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




# 加载echarts4r包
library(echarts4r)
library(ECharts2Shiny)
library(patchwork)
library(cowplot)
# 假设我们有以下数据
sales_data <- data.frame(
  date = as.Date('2023-01-01') + 0:29,
  sales = rnorm(30, mean = 1000, sd = 200) # 随机生成一些销售数据
)

category_sales <- data.frame(
  category = c('Electronics', 'Clothing', 'Furniture', 'Toys'),
  sales = c(15000, 12000, 8000, 5000) # 不同商品类别的销售额
)

funnel_data <- data.frame(
  stage = c('Visit', 'Click', 'Add to Cart', 'Purchase'),
  value = c(10000, 7000, 5000, 3000) # 用户行为漏斗数据
)

# 创建销售额随时间变化的折线图
sales_line <- sales_data %>%
  e_charts(date) %>%
  e_line(sales) %>%
  e_title("Sales Over Time")

# 创建不同商品类别的销售额柱状图
category_bar <- category_sales %>%
  e_charts(category) %>%
  e_bar(sales) %>%
  e_title("Sales by Category")

# 创建用户行为漏斗图
funnel <- funnel_data %>%
  e_charts(stage) %>%
  #e_funnel(value) %>%
  e_title("用户线行为价值")

#update.packages('echarts4r')
#remotes::install_github("JohnCoene/echarts4r")
library(echarts4r)
# install.packages("remotes")
#如果你在中国
#remotes::install_git("https://gitee.com/JohnCoene/echarts4r")
remotes::install_git("https://gitee.com/JohnCoene/echarts4r.assets")
remotes::install_git("https://gitee.com/JohnCoene/echarts4r.maps")

#remotes::install_github('JohnCoene/echarts4r.maps')

# 使用e_grid将图表组合在一起
dashboard <- e_grid(
  e_row(e_col(6, sales_line), e_col(6, category_bar)), # 第一行：折线图和柱状图
  e_row(e_col(12, funnel)) # 第二行：漏斗图
)

dashboard <- e_grid(sales_line,category_bar, # 第一行：折线图和柱状图
                   funnel) # 第二行：漏斗图

p1<-sales_line
p2<-category_bar
p3<-funnel
# 展示看板
(p1+p2+plot_layout(ncol = 1))+p3


