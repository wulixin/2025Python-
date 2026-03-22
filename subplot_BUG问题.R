
library(GGally)
library(highcharter)
library(dygraphs)
charts <- lapply(1:9, function(x) {
  hchart(china_stocksdata,"line",hcaes(Date,Close))
})

if (interactive()) {
  hw_grid(charts, rowheight = 300)
}



