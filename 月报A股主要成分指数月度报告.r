
library(tidyverse)
library(lubridate)

# 直接输入原始数据，将 "--" 视为缺失
df <- read.table(text = '
日期	上证综指	深证综指	沪深300	深证成指	创业板指	上证50	科创50	北证50
2014年	52.87	33.80	51.66	35.62	12.83	63.93	--	--
2015年	9.41	63.15	5.58	14.98	84.41	-6.23	--	--
2016年	-12.31	-14.72	-11.28	-19.64	-27.71	-5.53	--	--
2017年	6.56	-3.54	21.78	8.48	-10.67	25.08	--	--
2018年	-24.59	-33.25	-25.31	-34.42	-28.65	-19.83	--	--
2019年	22.30	35.89	36.07	44.08	43.79	33.58	--	--
2020年	13.87	35.20	27.21	38.73	64.96	18.85	39.30	--
2021年	4.80	8.62	-5.20	2.67	12.02	-10.06	0.37	--
2022年	-15.13	-21.92	-21.63	-25.86	-29.37	-19.52	-31.35	-5.79
2023年	-3.70	-6.97	-11.38	-13.54	-19.41	-11.73	-11.24	14.92
2024年	12.67	6.51	14.68	9.34	13.23	15.42	16.07	-4.14
2025年1-9月	15.84	28.71	17.94	29.88	51.20	11.33	51.20	47.29
2024年1-9月	12.15	4.88	17.10	10.55	15.00	18.45	2.39	-18.64
2024年2月	8.13	10.49	9.35	13.61	14.85	7.05	17.94	9.73
2024年3月	0.86	2.38	0.61	0.75	0.62	0.07	-5.57	-8.11
2024年4月	2.09	0.48	1.89	1.98	2.21	2.04	0.62	-3.73
2024年5月	-0.58	-1.50	-0.68	-2.32	-2.87	-0.08	-3.16	-5.24
2024年6月	-3.87	-6.45	-3.30	-5.51	-6.74	-2.73	-4.19	-8.11
2024年7月	-0.97	-0.45	-0.57	-1.07	0.28	-0.81	4.40	1.26
2024年8月	-3.28	-4.13	-3.51	-4.63	-6.38	-1.69	-6.62	-8.85
2024年9月	17.39	24.82	20.97	26.13	37.62	17.99	25.67	34.60
2024年10月	-1.70	3.33	-3.16	0.58	-0.49	-4.44	11.13	43.80
2024年11月	1.42	1.26	0.66	0.19	2.75	-0.31	3.91	1.25
2024年12月	0.76	-2.95	0.47	-1.86	-3.71	2.28	-1.83	-19.08
2025年1月	-3.02	-2.37	-2.99	-2.48	-3.63	-3.77	-3.42	1.95
2025年2月	2.16	5.97	1.91	4.48	5.16	2.14	12.95	23.53
2025年3月	0.45	-0.99	-0.07	-1.01	-3.07	1.01	-5.20	-2.74
2025年4月	-1.70	-4.46	-3.00	-5.75	-7.40	-1.22	-1.01	4.72
2025年5月	2.09	2.94	1.85	1.42	2.32	1.73	-3.50	5.83
2025年6月	2.90	5.22	2.50	4.23	8.02	1.24	2.70	2.73
2025年7月	3.74	4.83	3.54	5.20	8.14	2.36	4.43	-1.68
2025年8月	7.97	12.35	10.33	15.32	24.13	7.22	28.00	10.64
2025年9月	0.64	3.10	3.20	6.54	12.04	0.42	11.48	-2.90
', header = TRUE, sep = "\t", na.strings = "--")

## 拆分为三类数据
# 年度：如 "2014年"
annual_df <- df %>% filter(str_detect(日期, "^\\d{4}年$"))

# 1-9月：如 "2024年1-9月"
ytd_df   <- df %>% filter(str_detect(日期, "年1-9月"))

# 月度：含“月”但不含“1-9月”
monthly_df <- df %>% filter(str_detect(日期, "月$") & !str_detect(日期, "1-9月"))


library(tidyverse)
library(lubridate)

# 确保 monthly_df 已定义
monthly_df <- df %>% 
  filter(str_detect(日期, "月$") & !str_detect(日期, "1-9月"))

# 正确解析日期，并保留所有数值列
monthly_clean <- monthly_df %>%
  mutate(
    date = parse_date_time(日期, orders = "ym", locale = "chinese"),
    date = date %m+% months(1) - days(1)
  ) %>%
  select(date,沪深300,创业板指,上证50,科创50,北证50)

monthly_clean %>%
  pivot_longer(cols = -date, names_to = "指数", values_to = "涨跌幅") %>%
  filter(!is.na(涨跌幅)) %>%  # 自动排除缺失
  ggplot(aes(date, 涨跌幅, color = 指数)) +
  geom_line(size = 1) +
  geom_point() +
  labs(title = "2024–2025月度涨跌幅走势", y = "涨跌幅（%）") +
  theme_minimal()



library(tidyverse)
library(lubridate)

annual_plot <- annual_df %>%
  mutate(year = as.numeric(str_sub(日期, 1, 4))) %>%
  select(year,上证50,上证综指,深证成指,科创50,北证50, 创业板指, 沪深300) %>%  # 聚焦核心指数
  pivot_longer(-year, names_to = "index", values_to = "return")

ggplot(annual_plot, aes(year, return, color = index)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray60") +
  geom_line(size = 1.1) +
  geom_point(size = 2) +
  scale_color_manual(values = c(
    "科创50" = "#1f77b4", "北证50" = "#ff7f0e","上证综指" = "yellow",'上证50'='blue',
    "创业板指" = "#2ca02c", "沪深300" = "#d62728",'深证成指'='pink'
  )) +
  labs(
    title = "主要指数年度涨跌幅（2014–2024）",
    subtitle = "反映A股牛熊周期：2015、2019–2020为牛市；2018、2022为熊市",
    y = "涨跌幅（%）", x = "年份"
  ) +
  theme_minimal()



ytd_plot <- ytd_df %>%
  mutate(year = as.numeric(str_sub(日期, 1, 4))) %>%
  select(year, 上证综指, 深证成指, 创业板指, 科创50, 北证50) %>%
  pivot_longer(-year, names_to = "index", values_to = "return")

ggplot(ytd_plot, aes(x = index, y = return, fill = factor(year))) +
  geom_col(position = "dodge", width = 0.7) +
  scale_fill_manual(values = c("2024" = "lightblue", "2025" = "orange")) +
  geom_text(aes(label = sprintf("%.1f%%", return)), 
            position = position_dodge(width = 0.7), vjust = -0.5, size = 3) +
  labs(
    title = "2024年 vs 2025年1–9月累计涨跌幅对比",
    y = "涨跌幅（%）", x = "指数", fill = "年份"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))


# 解析日期（安全方式）
monthly_clean <- monthly_df %>%
  mutate(
    date = parse_date_time(日期, orders = "ym", locale = "chinese"),
    date = date %m+% months(1) - days(1)
  ) %>%
  select(date, 上证综指, 沪深300, 创业板指, 科创50, 北证50)

# 转长格式
monthly_long <- monthly_clean %>%
  pivot_longer(cols = -date, names_to = "index", values_to = "return") %>%
  mutate(
    group = case_when(
      index %in% c("上证综指", "沪深300") ~ "大盘蓝筹",
      TRUE ~ "成长风格（创业板/科创/北证）"
    )
  )

ggplot(monthly_long, aes(date, return, color = index)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray60") +
  geom_line(size = 1) +
  geom_point(size = 1.5) +
  facet_wrap(~group, scales = "free_y", ncol = 1) +
  scale_color_brewer(type = "qual", palette = "Set1") +
  labs(
    title = "2024–2025月度涨跌幅：大盘稳健，成长风格弹性更大",
    subtitle = "注：2024年9月、2025年8月出现显著反弹",
    y = "涨跌幅（%）", x = "月份"
  ) +
  theme_minimal()


#A股呈“牛短熊长”，2020年后波动收敛


#2025年成长板块（尤其北证、科创）显著强于2024年


#短期反弹集中在9月（政策窗口）、8月（流动性改善）
