

library(ggplot2)
library(tidyr)
library(tidyverse)
library(dplyr)

data <- data.frame(
  Method = c("其他估值方法", "折现现金流法", "可比交易法", "PEG", "EV/EBITDA", "PS", "PB", "PE"),
  Value = c(50, 100, 150, 200, 250, 300, 350, 400)
)


ggplot(data, aes(x = Method, y = Value, fill = Method)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "估值区间", x = "估值方法", y = "估值区间（元）") +
  theme_minimal() +
  #theme(axis.text.x = element_text(angle = 90, vjust = 0.5)) +
  scale_fill_manual(values = c("blue", "green", "orange", "red", "purple", "yellow", "pink", "brown"))+
  geom_hline(yintercept = 130, color = "red", linetype = "dashed")


#####################

data <- data.frame(
  Method = c("高盛预测股价", "FCFF折现现金流法",  "PEG"),
  Value = c(178, 157.46, 150.26)
)


ggplot(data, aes(x = Value, y = Method, fill = Method)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "不同估值法相互印证估值区间", x = "估值区间（元）", y = "估值方法") +
  theme_minimal() +
  #theme(axis.text.x = element_text(angle = 90, vjust = 0.5)) +
  scale_fill_manual(values = c("orange","brown", "purple"))+
  geom_vline(xintercept = 130, color = "red", linetype = "dashed",size=2.5)

current_price_label <- "目前股价130元"
current_price_x <- 130
current_price_y <- 5

# 使用 geom_text() 添加标签
p + geom_text(aes(x = current_price_x, y = current_price_y, label = current_price_label),
                   hjust = 0, vjust = -0.5, size = 40, color = "yellow")



p


ggplot(data, aes(x = Method, y = Value, fill = Method)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "估值区间", x = "估值方法", y = "估值区间（元）") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5)) +
  scale_fill_manual(values = c("blue", "green", "orange", "red", "purple", "yellow", "pink", "brown"))






