

# 加载 ggplot2 包
library(ggplot2)

# 创建数据框
df <- data.frame(
  x = rep(1:10, 2),
  y = c(rnorm(10, mean = 5), rnorm(10, mean = 10)),
  group = rep(c("A", "B"), each = 10)
)

# 创建 ggplot
ggplot(df, aes(x = x, y = y, color = group, shape = group)) +
  geom_point(size = 3) +  # 绘制点，并设置点的大小
  scale_color_manual(values = c("A" = "blue", "B" = "red")) +  # 手动设置颜色
  scale_shape_manual(values = c(16, 17)) +  # 手动设置点的形状
  labs(
    title = "Complex ggplot2 Example with Horizontal Lines",
    x = "X Axis Label",
    y = "Y Axis Label"
  ) +
  theme_minimal() +  # 使用最小主题
  theme(legend.title = element_blank()) +  # 移除图例标题
  # 为组 A 添加横线
  geom_hline(data = subset(df, group == "A"), aes(yintercept = mean(y, na.rm = TRUE)), 
             color = "blue", linetype = "dashed", size = 0.75) +
  # 为组 B 添加横线
  geom_hline(data = subset(df, group == "B"), aes(yintercept = mean(y, na.rm = TRUE)), 
             color = "red", linetype = "solid", size = 0.75)



# 计算均值
mean_y_A <- mean(df$y[df$group == "A"], na.rm = TRUE)
mean_y_B <- mean(df$y[df$group == "B"], na.rm = TRUE)

# 创建 ggplot
p <- ggplot(df, aes(x = x, y = y, color = group, shape = group)) +
  geom_point(size = 3) +
  scale_color_manual(values = c("A" = "blue", "B" = "red")) +
  scale_shape_manual(values = c(16, 17)) +
  labs(
    title = "Complex ggplot2 Example with Horizontal Lines",
    x = "X Axis Label",
    y = "Y Axis Label"
  ) +
  theme_minimal() +
  theme(legend.title = element_blank()) +
  # 为组 A 添加横线
  annotate("hline", yintercept = mean_y_A, color = "blue", linetype = "dashed", size = 0.75) +
  # 为组 B 添加横线
  annotate("hline", yintercept = mean_y_B, color = "red", linetype = "solid", size = 0.75)
p

