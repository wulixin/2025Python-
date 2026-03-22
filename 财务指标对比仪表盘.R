

library(shiny)
library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)

set.seed(123)  # 设置随机种子以确保结果可重复
data <- data.frame(
  Year = rep(2016:2019, each = length(unique(c("资产负债率", "流动比率", "销售毛利率", "销售净利率", "总资产周转率", "营业收入增长率", "应付账款周转率", "资本积累率")))),
  Category = rep(c("资产负债率", "流动比率", "销售毛利率", "销售净利率", "总资产周转率", "营业收入增长率", "应付账款周转率", "资本积累率"), times = 4),
  Value = rnorm(32 * 8, mean = 50, sd = 10)  # 生成32*8个随机数，均值为50，标准差为10
)

ui <- fluidPage(
  titlePanel("财务指标对比仪表盘"),
  sidebarLayout(
    sidebarPanel(
      selectInput("category", "选择指标:", choices = unique(data$Category)),
      sliderInput("year", "选择年份范围:", min = 2016, max = 2019, value = c(2016, 2019))
    ),
    mainPanel(
      plotOutput("chart", height = "400px")
    )
  )
)


server <- function(input, output) {
  output$chart <- renderPlot({
    # 过滤数据，只保留用户选择的指标和年份范围
    filtered_data <- data %>%
      filter(Category == input$category, Year >= min(input$year), Year <= max(input$year))
    
    # 为了简化示例，我们只绘制起始年份的图表
    start_year <- min(input$year)
    filtered_data_for_plot <- filtered_data %>%
      filter(Year == start_year)
    
    # 绘制图表
    ggplot(filtered_data_for_plot, aes(x = as.factor(Year), y = Value, color = as.factor(Category))) +  # 注意：这里将Year转换为因子以在x轴上正确显示年份
      geom_line(stat = "identity") +  # 使用stat = "identity"来绘制实际的数据点连线
      geom_point() +  # 添加数据点
      labs(x = "年份", y = "指标值", title = paste("年份", start_year, " ", input$category, "趋势图")) +  # 设置图表标题
      theme_minimal() +  # 使用简洁的主题
      theme(legend.position = "none")  # 隐藏图例（因为我们只绘制了一个指标的图表）
  })
}

shinyApp(ui=ui,server = server)













