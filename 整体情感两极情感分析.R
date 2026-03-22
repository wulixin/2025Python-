
# 读取停用词表（注意编码，常见为 UTF-8）
stopwords <- readLines("//Users//wulixin//Desktop//百度停用词表.txt", encoding = "UTF-8")

# 查看前几行
head(stopwords)

# 清洗：去除前后空格、制表符、换行符
stopwords <- trimws(stopwords)

# 去除空行
stopwords <- stopwords[stopwords != ""]

# 去重
stopwords <- unique(stopwords)

# 查看清理后的结果
head(stopwords)
length(stopwords)  # 显示总词数

# 保存为 UTF-8 编码的停用词表
writeLines(stopwords, "//Users//wulixin//Desktop//百度cleaned_stopwords.txt")


# 情感分析（示例）
library(readxl)
library(stringr)
library(dplyr)

# 加载原始评论数据
reviews <- read.csv("//Users//wulixin//Desktop//user_reviews.csv", stringsAsFactors = FALSE)

# 查看 App 名称分布
table(reviews$AppName)


library(jiebaR)

# 初始化 jieba 分词引擎
segger <- worker()

# 分词函数
tokenize <- function(text) {
  unlist(lapply(text, function(x) segger[x]))
}

# 对评论进行分词
tokens_list <- tokenize(reviews$Review)

# 清洗空评论（去除清洗后为空的评论）
non_empty_indices <- which(sapply(tokens_list, length) > 0)

# 保留非空评论的分词结果
tokens_list_clean <- tokens_list[non_empty_indices]

# 保留对应的原始数据（用于 AppName 等信息）
reviews_filtered <- reviews[non_empty_indices, ]


# 读取情感词汇表
emotions <- read_excel("//Users//wulixin//Desktop//情感词汇本体.xlsx", sheet = "词性new")

# 构建情感词典（按情感分类组织关键词）
emotion_tags <- unique(emotions$情感分类)
emotion_dict <- list()
for (tag in emotion_tags) {
  words <- emotions$词语[emotions$情感分类 == tag]
  emotion_dict[[tag]] <- words
}

# 定义情感评分函数
get_emotion_scores <- function(tokens, emotion_dict, emotions) {
  scores <- sapply(names(emotion_dict), function(tag) {
    matching_words <- intersect(tokens, emotion_dict[[tag]])
    if (length(matching_words) > 0) {
      total_strength <- sum(emotions$强度[match(matching_words, emotions$词语)])
      return(total_strength)
    } else {
      return(0)
    }
  })
  return(scores)
}

# 批量计算情感得分
emotion_scores <- lapply(tokens_list_clean, get_emotion_scores, emotion_dict = emotion_dict, emotions = emotions)

# 转换为矩阵形式
emotion_matrix <- do.call(rbind, emotion_scores)

# 查看前几行
head(emotion_matrix)


library(dplyr)

# 按 App 分组统计平均情感得分
app_summary <- emotion_df %>%
  group_by(AppName) %>%
  summarise(across(everything(), mean, na.rm = TRUE))

# 查看结果
print(app_summary)

total_scores <- colSums(emotion_matrix)
barplot(total_scores, las = 2, col = rainbow(length(total_scores)), main = "整体情感分布")


library(fmsb)
unique(sentiment_data$情感类)
# 示例：选取 5 种情感进行对比
selected_tags <- c("PA", "PH", "PB", "NB", "PC")

radarchart(app_summary[selected_tags],
           vlabels = selected_tags,
           title = "不同 App 用户情感雷达图",
           pty.axes = "v")


## 查看情感得分分布
# 查看每条评论的总情感强度
emotion_df$total_score <- rowSums(emotion_df[, -1])

# 查看有多少条评论的情感得分为 0
zero_emotion_count <- sum(emotion_df$total_score == 0)
cat("情感得分为 0 的评论数:", zero_emotion_count, " / ", nrow(emotion_df), "\n")

#####
# 构建极性映射（1: 正向, 2: 负向）
polarity_map <- setNames(emotions$极性, emotions$词语)

# 定义情感极性打分函数
get_polarity_score <- function(tokens, polarity_map) {
  matched_words <- tokens[tokens %in% names(polarity_map)]
  if (length(matched_words) > 0) {
    scores <- unlist(lapply(matched_words, function(word) {
      if (polarity_map[[word]] == 1) return(1) else return(-1)
    }))
    return(sum(scores))
  } else {
    return(0)
  }
}

# 批量计算情感极性得分
polarity_scores <- sapply(tokens_list_clean, get_polarity_score, polarity_map = polarity_map)

# 添加到 DataFrame
emotion_df$polarity <- polarity_scores

# 查看结果
table(emotion_df$polarity)


###情感极性分布图
library(ggplot2)

# 情感极性分布柱状图
ggplot(emotion_df, aes(x = factor(polarity))) +
  geom_bar(fill = "steelblue") +
  labs(title = "用户评论情感极性分布", x = "情感极性", y = "评论数量") +
  theme_minimal()



