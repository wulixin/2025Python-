library(shiny)

shinyApp(
  ui = dashboardPage(
    header = dashboardHeader(),
    sidebar = dashboardSidebar(),
    controlbar = dashboardControlbar(),
    footer = dashboardFooter(),
    title = "test",
    body = bs4DashBody(
      fluidRow(
        valueBox(
          value = 3200,
          subtitle = "整数关口",
          color = "primary",
          icon = icon("cart-shopping"),
          footer = div("纵横资本")
        ),
        valueBox(
          value = "4000",
          subtitle = "下跌数量",
          color = "indigo",
          icon = icon("gears"),
          footer = div("纵横资本")
        ),
        valueBox(
          value = "比较差",
          subtitle = "赚钱效应",
          color = "indigo",
          icon = icon("gears"),
          footer = div("纵横资本")
        ),
        valueBox(
          value = "7000亿",
          subtitle = "量能情况主动权",
          color = "teal",
          icon = icon("sliders"),
          footer = div("纵横资本") )
      )
    )
  ),
  server = function(input, output) {}
)
