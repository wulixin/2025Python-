


TJ<-read_excel('//Users//wulixin//Desktop//理想伴郎.xlsx',sheet="男生2")

library(wordcloud2)

wordcloud2(TJ, color = "random-light", backgroundColor = "gray")


########词云图可视化
library(d3wordcloud)
d3wordcloud(TJ$Var1, TJ$Freq, colors = c("#000000", "#0000FF", "#FF0000"))

library(ggwordcloud)
library(ggcorrplot)
library(corrplot)
library(showtext)
library(plotly)

showtext_auto(enable=TRUE)
font_add('Songti','Songti.ttc')
font_families()
#devtools::install_github("lepennec/ggwordcloud")

#
heart_mask <- png::readPNG(system.file("extdata/hearth.png", package = "ggwordcloud"))

# 绘制词云图，使用爱心形状的蒙版
ggplot(TJ, aes(label = Var1, size = Freq)) +
  geom_text_wordcloud_area(mask = heart_mask, rm_outside = TRUE) +
  scale_size_area(max_size = 40) +
  theme_minimal() +
  coord_fixed()


figPath = system.file("examples/t.png",package = "wordcloud2")
wordcloud2(TJ, figPath = figPath, size = 1.5,color = "skyblue")

letterCloud(TJ, word = "R", size = 2)







