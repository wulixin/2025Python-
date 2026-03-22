


library(lubridate)
lvl_opts <-  list(
  list(
    level = 1,
    borderWidth = 2,
    borderColor = "brown",
    dataLabels = list(
      enabled = TRUE,
      align = "left",
      verticalAlign = "top",
      style = list(
        fontSize = "20px", 
        textOutline = FALSE,
        color = "red",
        fontWeight = "bold"
      )
    )
  ),
  list(
    level = 2,
    borderWidth = 2,
    borderColor = "white",
    colorVariation = list(key = "brightness", to = 0.250),
    dataLabels = list(enabled = TRUE,align = "right",
                      verticalAlign = "bottom",
                      style = list(fontSize = "15px",
                                   textOutline = FALSE, 
                                   color = "red", 
                                   fontWeight = "blod")
    )
  ),
  list(
    level = 3,
    borderWidth = 2,
    borderColor = "brown",
    colorVariation = list(key = "brightness", to = 0.50),
    dataLabels = list(enabled = TRUE,
                      style = list(fontSize = "18px",
                                   textOutline = FALSE, 
                                   color = "black", 
                                   fontWeight = "normal")
    )
  )
)


treemap_data4 <- df_all%>%
  #filter(industry_4 %in% cxcount3$industry_4)%>%
  filter(industry_3=="商业银行")%>%
  mutate(category = gsub(" ", "-",industry_3),
         subcategory = gsub(" ", "-",area),
         ratio=as.numeric(pct_chg),
         Volume=as.numeric(vol)) %>%
  select(category, subcategory,name,Volume,ratio)

pkmn_min <- treemap_data4 %>% 
  select(category,subcategory,name) %>%
  mutate(category = stringr::str_to_title(category)) %>% 
  mutate(subcategory= ifelse(is.na(subcategory), category, paste(category, "行业", subcategory))) %>%
  mutate(val = 1)


hchart(
  data_to_hierarchical(treemap_data4,c("category","subcategory","name"), 
                       size=Volume, colors = rev(viridis(4))),type = "treemap",
  allowDrillToNode = TRUE,tooltip = list(valueDecimals = FALSE),levels = lvl_opts) %>% 
  hc_chart(
    style = list(fontFamily = "Gloria Hallelujah")) %>% 
  hc_title(text = "2024年已上市商业银行区域分布",
           style = list(fontFamily = "Gloria Hallelujah",fontSize = "50px", color = "red", fontWeight = "bold")) %>% 
  hc_size(height = 950,width = 1580)%>%
  hc_add_theme(hc_theme_sandsignika())
  #hc_add_theme(hc_theme_darkunica())
  #hc_add_theme(hc_theme_ffx())
  #hc_add_theme(hc_theme_google())
  #hc_add_theme(hc_theme_tufte2())
  #hc_add_theme(hc_theme_monokai())
  #hc_add_theme(hc_theme_ft())
  #hc_add_theme(hc_theme_darkunica())
  #hc_add_theme(hc_theme_sparkline())

###########################################
# 综合性银行分布   成交量与上市时间

df_all$year<-year(df_all$list_date)


hc <- hchart(df_all%>%filter(industry_3=="商业银行"),"point",
              hcaes(
                year,amount, name =name, size = close,
                group =name)) %>%
  hc_yAxis(type = "logarithmic")%>%
  hc_plotOptions(series = list(
    boderWidth = 0,
    dataLabels = list(enabled = TRUE))) 



hc %>%
  hc_tooltip(useHTML = TRUE,
             pointFormatter = tooltip_chart(accesor = "ttdata"))

hc %>%
  hc_tooltip(useHTML = TRUE, pointFormatter = tooltip_chart(
    accesor = "ttdata",
    hc_opts = list(chart = list(type = "column"))
  ))%>%
hc_plotOptions(series = list(
  boderWidth = 0,
  dataLabels = list(enabled = TRUE)))%>%
  hc_title(
    text = "商业银行上市节奏 <i>股价与</i> 和 <b>成交量</b>",
    margin = 30,
    align = "center",
    style = list(color = "red", useHTML = TRUE))


