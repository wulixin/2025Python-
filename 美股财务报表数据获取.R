


library(jrvFinance)
PublicWorksFinanceIT
tidyfinance
yahoofinancer
yfR



# 导入必要的库
library(quantmod)

# 设置代码以获取股票数据
symbol <- "AAPL"
exchange <- "NYSE"
currency <- "USD"

# 获取股票的财务报表
financials <- getFinancials(symbol, src="yahoo", auto.assign=TRUE)

# 获取每个财务报表的日期和标签
dates <- names(financials)
tags <- sapply(financials, function(x) names(x$fiscalFilingDate))

# 提取财务报表的日期和标签，并创建数据框
df <- data.frame(
  date = unlist(dates),
  tag = unlist(tags),
  stringsAsFactors = FALSE
)

# 将日期转换为日期对象
df$date <- as.Date(df$date)

# 按标签分组并计算每个标签的最后一个日期
last_dates <- df %>%
  group_by(tag) %>%
  summarise(last_date = max(date))

# 获取上市的日期和当前的财务报表日期
listing_date <- getSymbols(symbol, src="yahoo", auto.assign=FALSE, return.all=FALSE)$listing_date
current_date <- Sys.Date()

# 计算上市至当前日期的财务报表周期
intraday <- "daily"
periodicity <- ifelse(intraday == "daily", 1, 2)

# 计算每个财务报表标签的周期
last_dates$period <- (last_dates$last_date - listing_date) / periodicity + 1

# 输出结果
print(last_dates)

