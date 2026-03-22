

library(TSstudio)
library(TSclust)
library(timetk)
library(tidymodels)
library(timechange)
library(timetk)
library(modelStudio)
library(modeltime)
library(ModelMetrics)


m4_monthly %>%
  group_by(id) %>%
  plot_time_series_regression(
    .date_var     = date,
    .formula      = log(value) ~ as.numeric(date) + month(date),
    .facet_ncol   = 2,
    .interactive  = FALSE,
    .show_summary = FALSE
  )

library(showtext)
library(plotly)

showtext_auto(enable=TRUE)
font_add('Songti','Songti.ttc')
font_families()
china_stocksdata%>%
  filter(area=="江苏")%>%
  group_by(name) %>%
  plot_time_series(desc(Date), Close,             # Apply a Log Transformation
                   #.color_var = week(Date),      # Color applied to Week transformation
                   # Facet formatting
                   .facet_ncol = 3, 
                   #.facet_scales = "free", 
                   .interactive = interactive)

china_stocksdata%>%
  filter(area=="江苏")%>%
  group_by(name) %>%
  plot_time_series(desc(Date), Close, 
                   .facet_ncol = 3, #.facet_scales = "free",
                   .interactive = interactive)



library(TSclust)
library(MTS)
xt=matrix(rnorm(1500),500,3)
MTSplot(xt)

