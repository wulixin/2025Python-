#########################################################################
#
#
#               AI训练切片器技能高级--财务报表分析  相对估值法则
#  
#
########################################################################

# 安装并加载必要的包
library(shiny)
library(DT)
library(ggplot2)
library(dplyr)
library(readr)


# 读取数据
company1_revenue <- read.csv("company1_revenue.csv")
company1_profit <- read.csv("company1_profit.csv")
company1_balance_sheet <- read.csv("company1_balance_sheet.csv")

company2_revenue <- read.csv("company2_revenue.csv")
company2_profit <- read.csv("company2_profit.csv")
company2_balance_sheet <- read.csv("company2_balance_sheet.csv")

ui1 <- fluidPage(
  titlePanel("相对估值法开发系统——财务报表对比分析"),
  sidebarLayout(
    sidebarPanel(
      selectInput("company", "选择公司:",
                  choices = c("公司1", "公司2")),
      selectInput("report", "选择报表:",
                  choices = c("收入表", "利润表", "资产负债表")),
      dateRangeInput("dateRange", "选择时间段:",
                     start = "2020-01-01",
                     end = Sys.Date())
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("表格视图", DT::dataTableOutput("table")),
        tabPanel("图表视图", plotOutput("plot"))
      )
    )
  )
)


server1 <- function(input, output, session) {
  
  reactive_data <- reactive({
    if (input$company == "公司1") {
      if (input$report == "收入表") {
        filtered_data <- company1_revenue %>% filter(Date >= as.Date(input$dateRange[1]) & Date <= as.Date(input$dateRange[2]))
      } else if (input$report == "利润表") {
        filtered_data <- company1_profit %>% filter(Date >= as.Date(input$dateRange[1]) & Date <= as.Date(input$dateRange[2]))
      } else if (input$report == "资产负债表") {
        filtered_data <- company1_balance_sheet %>% filter(Date >= as.Date(input$dateRange[1]) & Date <= as.Date(input$dateRange[2]))
      }
    } else {
      if (input$report == "收入表") {
        filtered_data <- company2_revenue %>% filter(Date >= as.Date(input$dateRange[1]) & Date <= as.Date(input$dateRange[2]))
      } else if (input$report == "利润表") {
        filtered_data <- company2_profit %>% filter(Date >= as.Date(input$dateRange[1]) & Date <= as.Date(input$dateRange[2]))
      } else if (input$report == "资产负债表") {
        filtered_data <- company2_balance_sheet %>% filter(Date >= as.Date(input$dateRange[1]) & Date <= as.Date(input$dateRange[2]))
      }
    }
    return(filtered_data)
  })
  
  output$table <- DT::renderDataTable({
    reactive_data()
  })
  
  output$plot <- renderPlot({
    data <- reactive_data()
    ggplot(data, aes_string(x = "Date", y = names(data)[ncol(data)])) +
      geom_line() +
      labs(title = paste("公司", input$company, " ", input$report),
           x = "日期",
           y = names(data)[ncol(data)])
  })
}

shinyApp(ui=ui1,serve=server1)
