###############################################################################
#
#                 手写量化交易的利器 3 风险指标的计算  - FFN 
#
################################################################################


# 策略收益率的计算 total returns  是一个用于衡量策略好坏的最为直观的概念
import ffn 
import pandas as pd 

# 累计资产序列
series = pd.Series([10000,10100,10300,10600])
# 计算收益率
result = ffn.calc_total_return(series)
# 输出结果
print(result)

# 策略年化收益率的计算

# 累计资产序列
series = pd.Series([10000,10100,10200,10300,10600])
# 计算收益率
result = ffn.calc_total_return(series)
# 将日收益率转换为年化收益率
ann_result = ffn.annualize(result,4,one_year=250)
# 输出结果
print(ann_result)


###  贝塔  基准收益率
#####当市场处于牛市的时,贝塔值大的策略占优,当市场处于熊市的时候,贝塔值小的策略占优;
beta=cov(D1,D2)/var(D2)


##  阿尔法   贝塔是策略在市场中面临的系统性风险,阿尔法是在市场中面临的非系统性风险，表示获取与市场波动无关的收益，也就是不依赖市场

### 的上涨而获得的收益。

Alpha= Rp - [Rf + Beta*(Rm - Rf)]

### 夏普比率
#####对于量化投资来说，往往高收益伴随着高风险，很多人都希望可以做到风险和收益的平衡；

Sharpe Ratio = (Rp - Rf)/标准差p

## 计算资产简单收益率
returns = ffn.to_returns(series)

## 计算夏普比率
sharpe = ffn.calc_sharpe(returns)

print(sharpe)


### 最大回撤率

## 计算最大回撤了
max_drawdown = ffn.calc_max_drawndown(series)

print(max_drawdown)

### 索提诺比率

## 与夏普比率类似，只不过夏普比率是在单位下行风险下所能获得的超额收益，这里的下行风险指的是向下波动的风险，也就是策略亏损的风险；

# 计算资产简单收益率
returns = ffn.to_returns(series)

# 计算索提诺比率
sortino = ffn.calc_sortino_ratio(returns)

print(sortino)


## 胜率和盈亏比

































