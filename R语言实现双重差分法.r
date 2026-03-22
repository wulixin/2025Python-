

#适合异质性处理效应分析，支持因果森林方法，能揭示不同特征对政策反应的差异

library(grf)

#专为合成双重差分（SDID）设计，支持多阶段处理评估，但需较强计量基础

library(synthdid)

#动态效应可视化
library(ggdid)

#（空间DID）可辅助分析
library(spdep)


#专门用于处理多期、交叠DID（TWFE）场景，能有效解决传统方法可能存在的负权重问题
library(did)

# 通过feglm函数可以方便地估计双向固定效应模型‌
library(fixest)