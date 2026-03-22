#########################################################################
#
#
#               AI训练切片器技能初级——3
#  
#
########################################################################

##数值单选按钮切片器； 
##文本输入框切片器；
# 加载所需的包
library(shiny)
library(dplyr)
library(ggplot2)
library(tidyr) # 用于处理数据框
library(purrr)
library(tidyverse)
# 定义一个示例数据集，并添加Description列
set.seed(123) # 为了结果可重复
data <- data.frame(
  ID = 1:100,
  Category = sample(c("A", "B", "C"), 100, replace = TRUE),
  Value = rnorm(100, mean = 50, sd = 10),
  Date = sample(seq(as.Date('2023-01-01'), as.Date('2023-12-31'), by="day"), 100, replace = TRUE),
  Description = sample(c("Item1", "Item2", "Item3", "Item4", "Item5"), 100, replace = TRUE)
)

data<-data%>%select(Date,Category,Value,Description)
str(data)
# 创建一个数值区间的因子变量，用于单选按钮切片器
data <- data %>%
  mutate(ValueGroup = cut(Value, breaks = c(-Inf, 40, 60, Inf), labels = c("低", "中", "高"), right = FALSE))

# 定义UI界面
ui <- fluidPage(
  titlePanel("复杂切片器示例"),
  
  sidebarLayout(
    sidebarPanel(
      # 类别切片器
      checkboxGroupInput("category", "选择类别:",
                         choices = c("A", "B", "C"),
                         selected = c("A", "B", "C")),
      
      # 数值范围切片器
      sliderInput("valueRange", "选择数值范围:",
                  min = min(data$Value, na.rm = TRUE),
                  max = max(data$Value, na.rm = TRUE),
                  value = range(data$Value, na.rm = TRUE)),
      
      # 数值单选按钮切片器
      radioButtons("valueGroup", "选择数值区间:",
                   choices = levels(factor(data$ValueGroup)),
                   selected = levels(factor(data$ValueGroup))[1]),
      
      # 日期范围切片器
      dateRangeInput("dateRange", "选择日期范围:",
                     start = min(data$Date, na.rm = TRUE),
                     end = max(data$Date, na.rm = TRUE)),
      
      # 文本输入框切片器
      textInput("searchTerm", "搜索描述:",
                value = "")
    ),
    
    # 主面板，显示筛选后的数据
    mainPanel(
      # 使用表格显示数据
      tableOutput("filteredDataTable"),
      
      # 使用图表显示数据（可选）
      plotOutput("filteredDataPlot")
    )
  )
)

# 定义服务器逻辑
server <- function(input, output) {
  # 根据用户的选择筛选数据
  filteredData <- reactive({
    data %>%
      filter(Category %in% input$category) %>%
      filter(Value >= input$valueRange[1] & Value <= input$valueRange[2]) %>%
      filter(ValueGroup == input$valueGroup) %>%
      filter(Date >= input$dateRange[1] & Date <= input$dateRange[2]) %>%
      filter(grepl(input$searchTerm, Description, ignore.case = TRUE))
  })
  
  # 输出筛选后的数据表格
  output$filteredDataTable <- renderTable({
    filteredData
  })
  
  # 输出筛选后的数据图表（可选）
  output$filteredDataPlot <- renderPlot({
    ggplot(filteredData, aes(x = Date, y = Value, color = Category)) +
      geom_line(stat = "summary", fun = "mean", group = 1) +
      theme_minimal() +
      labs(title = "筛选后的数据趋势", x = "日期", y = "数值")
  })
}

# 运行shiny应用
shinyApp(ui = ui, server = server)
