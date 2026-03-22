
library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)

data <- data.frame(
  Sales = c(2399728169.30, 570, 116),  # 2020年销售额、门店总数、2020年新开门店
  Category = c("2020年销售额", "门店总数", "2020年新开门店"),
  Product = c("下午茶", "儿童蛋糕", "蛋糕", "面包", "烘焙", "其他"),  # 商品类别
  Sales_Channel = c("线上", "微信", "美团", "淘宝", "京东", "官网"),  # 销售渠道（根据图片信息，但图片中未列出所有具体占比，这里假设了）
  Province = c("广东省", "湖北省", "福建省", "河南省", "湖南省", "重庆市"),  # 省份（根据图片信息）
  Sales_Amount = rep(500000000, 6)  # 假设的销售额，用于计算占比（实际应使用真实数据）
  )

data

ui <- dashboardPage(
  dashboardHeader(title = "销售数据分析"),
  dashboardSidebar(
    numericInput("sales", "2020年销售额:", value = 2399728169.30),
    numericInput("stores", "门店总数:", value = 570),
    numericInput("new_stores", "2020年新开门店:", value = 116)
  ),
  dashboardBody(
    fluidRow(
      box(title = "商品类别销售额占比", status = "primary", solidHeader = TRUE, plotOutput("category_sales")),
      box(title = "各销售渠道订单额占比", status = "primary", solidHeader = TRUE, plotOutput("sales_channel_sales"))
    ),
    fluidRow(
      box(title = "总体销售计划完成率", status = "primary", solidHeader = TRUE, plotOutput("sales_plan")),  # 注意：此图表需要额外数据支持
      box(title = "省销售额排行", status = "primary", solidHeader = TRUE, plotOutput("province_sales"))
    ),
    fluidRow(
      box(title = "订单及时交付率趋势", status = "primary", solidHeader = TRUE, plotOutput("order_delivery"))  # 注意：此图表需要时间序列数据支持
    )
  )
)



server <- function(input, output) {
  output$category_sales <- renderPlot({
    ggplot(subset(data, !is.na(Product)), aes(x = Product, y = Sales_Amount/sum(Sales_Amount, na.rm=TRUE)*100, fill = Product)) +
      geom_bar(stat = "identity") +
      labs(title = "商品类别销售额占比", x = "商品类别", y = "销售额占比 (%)") +
      theme_minimal()
  })
  
  output$sales_channel_sales <- renderPlot({
    ggplot(subset(data, !is.na(Sales_Channel)), aes(x = Sales_Channel, y = Sales_Amount/sum(Sales_Amount, na.rm=TRUE)*100, fill = Sales_Channel)) +
      geom_bar(stat = "identity") +
      labs(title = "各销售渠道订单额占比", x = "销售渠道", y = "订单额占比 (%)") +
      theme_minimal()
  })
  
  # 注意：以下图表需要额外数据支持，这里仅展示占位符的渲染方式
  output$sales_plan <- renderPlot({
    ggplot() + ggtitle("总体销售计划完成率") + xlab("时间/计划周期") + ylab("完成率 (%)") +
      theme_minimal()  # 实际应添加具体数据和几何对象
  })
  }
  


shinyApp(ui=ui,server = server)



