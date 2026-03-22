library(shiny)
library(bs4Dash)

shinyApp(
  ui = dashboardPage(
    header = dashboardHeader(),
    sidebar = dashboardSidebar(
      sidebarMenu(
        sidebarHeader("纵横资本"),
        menuItem(
          "自我介绍",
          tabName = "profile_card",
          icon = icon("desktop")
        ),
        menuItem(
          "斑马智能持仓风控系统",
          tabName = "valueBox"
        ))),
    controlbar = dashboardControlbar(),
    footer = dashboardFooter(),
    title = "boxProfile",
    body = dashboardBody(
      tabItems(
        tabItem(
          tabName = "profile_card",
          bs4Card(
            status = "primary",
            solidHeader = TRUE,
            boxProfile(
              image = "https://www.keaidian.com/uploads/allimg/180917/co1P91H05114-0-0.jpg",
              title = "Lixin Wu",
              subtitle = "FDA衍生品分析师,ETF策略师,CDA数据挖掘工程师,大智慧深度影响力证券投资顾问",
              bordered = TRUE,
              boxProfileItem(
                title = "金融行业从业时间",
                description = 7
              ),
              boxProfileItem(
                title = "Github跟随者",
                description = 232
              ),
              boxProfileItem(
                title = "WeChat公众号原创文章数",
                description = 350
              )
            ) )
        )
      )) ),
  server = function(input, output) {} )
