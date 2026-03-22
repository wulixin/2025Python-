#########################################################################
#
#
#               AI训练切片器技能初级——1
#  
#
########################################################################

library(shiny)

# 定义UI界面
ui <- fluidPage(
  # 标题
  titlePanel("数据切片器示例"),
  
  # 侧边栏布局，包含切片器（这里使用checkboxGroupInput作为示例）
  sidebarLayout(
    sidebarPanel(
      # 创建一个复选框组，允许用户选择多个类别
      checkboxGroupInput("category", "选择类别:",
                         choices = c("类别1", "类别2", "类别3"),
                         selected = c("类别1", "类别2", "类别3"))
    ),
    
    # 主面板，显示筛选后的数据
    mainPanel(
      # 使用表格显示数据
      tableOutput("filteredData")
    )
  )
)

# 定义服务器逻辑
server <- function(input, output) {
  # 假设我们有一个数据框
  data <- data.frame(
    ID = 1:10,
    Category = rep(c("类别1", "类别2", "类别3"), each = 3, length.out = 10),
    Value = rnorm(10)
  )
  
  # 根据用户的选择筛选数据
  filteredData <- reactive({
    subset(data, Category %in% input$category)
  })
  
  # 输出筛选后的数据
  output$filteredData <- renderTable({
    filteredData()
  })
}

# 运行shiny应用
shinyApp(ui = ui, server = server)

























