

library(tidyverse)
library(readxl)
library(openxlsx)

# 读取工作簿对象
wb <- loadWorkbook("/Users/wulixin/Desktop/期货月报数据.xlsx")

# 获取特定工作表的数据
raw_data <- read.xlsx(wb, sheet ='7月', startRow = 3, colNames = TRUE)

view(raw_data)
# 这会为所有重复的列名添加后缀以使其唯一
new_names <- make.unique(colnames(raw_data), sep = "_")
colnames(raw_data) <- new_names

# 步骤3: 现在可以安全地使用 fill()
cleaned_data <- raw_data %>%
  fill(交易所名称, .direction = "down") %>%
  filter(品种名称 != "总计")

head(cleaned_data)
view(cleaned_data)
colnames(cleaned_data)



library(openxlsx)

# 2. 获取所有工作表名称
sheet_names <- getSheetNames("/Users/wulixin/Desktop/期货月报数据.xlsx")
# 查看有哪些 sheet
print(sheet_names)

# 3. 创建一个空列表来存储每个月的数据
all_data <- list()

# 4. 循环遍历从 "1月" 到 "7月" 的工作表
for (month in c("1月", "2月", "3月", "4月", "5月", "6月", "7月")) {
  # 检查该月份的工作表是否存在
  if (month %in% sheet_names) {
    # 读取当前月份的数据
    raw_data <- read.xlsx(wb, sheet = month, startRow = 3, colNames = TRUE)
    
    # 处理重复的列名
    new_names <- make.unique(colnames(raw_data), sep = "_")
    colnames(raw_data) <- new_names
    
    # 添加一个表示月份的列
    raw_data$Month <- month
    
    # 将当前月份的数据添加到列表中
    all_data[[month]] <- raw_data
  } else {
    cat("警告：工作表 '", month, "' 不存在。\n")
  }
}

# 5. 将所有月份的数据合并成一个大表格
# 使用 rbind() 将所有列表中的数据框垂直合并
combined_data <- do.call(rbind, all_data)

# 这会为所有重复的列名添加后缀以使其唯一
new_names <- make.unique(colnames(combined_data), sep = "_")
colnames(combined_data) <- new_names

# 步骤3: 现在可以安全地使用 fill()
cleaned_data <- combined_data %>%
  fill(交易所名称, .direction = "down") %>%
  filter(品种名称 != "总计")

# 假设您的 clean_data 已经存在，并且列名是您提供的那些（包含点号和下标）
# 我们需要将这些列名修改为更规范、无歧义的名称

# 使用 rename() 函数进行重命名
cleaned_data <- cleaned_data %>%
  # 重新命名列，使用简洁、无特殊字符的名称
  rename(
    Exchange = `交易所名称`,
    Commodity = `品种名称`,
    Volume_Jul = `本月成交量（手）`,
    Volume_YoY = `去年同期成交量（手）`,
    Volume_YoY_Change = `同比增减（％）`,
    Volume_Last_Month = `上月成交量（手）`,
    Volume_Ring_Change = `环比增减（％）`,
    Volume_Share_National = `本月成交量占全国份额（％）`,
    Value_Jul = `本月成交额.（亿元）`, 
    Value_YoY = `去年同期成交额（亿元）`,
    Value_YoY_Change = `同比增减（％）_1`,
    Value_Last_Month = `上月成交额.（亿元）`, 
    Value_Ring_Change = `环比增减（％）_1`,
    Value_Share_National = `本月交易额占全国份额（％）`,
    Volume_Cumulative = `今年累计成交总量（手）`,
    Volume_Cumulative_YoY = `去年同期成交总量（手）`,
    Volume_Cumulative_YoY_Change = `同比增减（％）_2`,
    Volume_Cumulative_Share = `今年累计成交总量占全国份额(%)`,
    Value_Cumulative = `今年累计成交总额（亿元）`,
    Value_Cumulative_YoY = `去年同期成交总额（亿元）`,
    Value_Cumulative_YoY_Change = `同比增减（％）_3`,
    Value_Cumulative_Share = `今年累计成交总额占全国份额(%)`,
    Position_End = `本月月末持仓量(手）`,
    Position_Share_National = `本月月末持仓量占全国份额（%）`,
    Position_Last_Month = `上月月末持仓量（手）`,
    Position_Ring_Change = `环比增减（％）_2`
  ) %>%
  mutate_at(vars(starts_with("Volume"), starts_with("Value"), starts_with("Position")), as.numeric) %>%
  mutate_at(vars(ends_with("_Change"), ends_with("_Share")), ~ . / 100)

# 假设 df 已经是经过 fill() 和 rename() 处理后的 cleaned_data
df <- cleaned_data
# 6. （可选）将合并后的数据保存为新的Excel文件
write.xlsx(df, "/Users/wulixin/Desktop/综合月报数据.xlsx", rowNames = FALSE)
