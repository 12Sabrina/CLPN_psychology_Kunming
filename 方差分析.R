###加载基本工具包###
library(glmnet)
library(qgraph)
library(lavaan)
library(readxl)
library(bootnet)

###数据准备和处理###
myData <- read_excel("/Users/suyiyu/Desktop/4心理学科研/昆明数据网络分析/用于CLPN.xlsx", sheet = "Sheet1")  # 读取数据
colnames(myData) <- colnames(myData)  # 定义列名
myData <- na.omit(myData)  # 删除包含缺失值的行
nrow(myData)  # 查看剩下有效样本量数目

# 加载必要的包
library(dplyr)
library(tidyr)

# 创建年龄组
myData <- myData %>%
  mutate(AgeGroup = case_when(
    Age >= 12 & Age <= 25 ~ "12-25",
    Age > 25 & Age <= 59 ~ "25-59",
    Age >= 60 ~ "60+"
  ))

# 创建新变量 PSQI_1，为多个变量的和
myData$PSQI_1 <- rowSums(myData[, c("PSQI_1.1", "PSQI_2.1", "PSQI_3.1", "PSQI_4.1", "PSQI_5.1", "PSQI_6.1", "PSQI_7.1")], na.rm = TRUE)
# 计算 GAD_1 的和
myData$GAD_1 <- rowSums(myData[, c("GAD-7_1.1", "GAD-7_2.1", "GAD-7_3.1", "GAD-7_4.1", "GAD-7_5.1", "GAD-7_6.1", "GAD-7_7.1")], na.rm = TRUE)

# 计算 PHQ_1 的和
myData$PHQ_1 <- rowSums(myData[, c("PHQ-9_1.1", "PHQ-9_2.1", "PHQ-9_3.1", "PHQ-9_4.1", "PHQ-9_5.1", "PHQ-9_6.1", "PHQ-9_7.1", "PHQ-9_8.1", "PHQ-9_9.1")], na.rm = TRUE)

# 计算 PSQI_2 的和
myData$PSQI_2 <- rowSums(myData[, c("PSQI_A.2", "PSQI_B.2", "PSQI_C.2", "PSQI_4.2", "PSQI_5.2", "PSQI_6.2", "PSQI_7.2")], na.rm = TRUE)

# 计算 GAD_2 的和
myData$GAD_2 <- rowSums(myData[, c("GAD-7_1.2", "GAD-7_2.2", "GAD-7_3.2", "GAD-7_4.2", "GAD-7_5.2", "GAD-7_6.2", "GAD-7_7.2")], na.rm = TRUE)

# 计算 PHQ_2 的和
myData$PHQ_2 <- rowSums(myData[, c("PHQ-9_1.2", "PHQ-9_2.2", "PHQ-9_3.2", "PHQ-9_4.2", "PHQ-9_5.2", "PHQ-9_6.2", "PHQ-9_7.2", "PHQ-9_8.2", "PHQ-9_9.2")], na.rm = TRUE)


# 加载必要的包
library(dplyr)
library(tidyr)
library(ggplot2)
library(stats)

# 定义分数变量列表
score_vars <- c("PSQI_1", "GAD_1", "PHQ_1", "PSQI_2", "GAD_2", "PHQ_2")

# 创建一个列表来存储 ANOVA 和 Tukey 的结果
anova_results <- list()
tukey_results <- list()

# 对每个分数变量进行方差分析并执行 Tukey HSD 事后检验
# 加载所需的库
library(dplyr)
library(tidyr)
library(broom)

# 用于存储 ANOVA 和 Tukey HSD 的结果
anova_results <- list()
tukey_results <- list()

# 用于存储最终输出的结果表格
final_results <- data.frame()

# 逐个检验不同分数
for (score in score_vars) {
  # ANOVA 分析
  anova_model <- aov(reformulate("AgeGroup", response = score), data = myData)
  anova_summary <- summary(anova_model)
  
  # 提取 p 值
  p_value <- anova_summary[[1]]$`Pr(>F)`[1]
  
  # 存储 ANOVA 结果
  anova_results[[score]] <- p_value
  
  # Tukey HSD 事后检验
  tukey_test <- TukeyHSD(anova_model)
  tukey_results[[score]] <- tukey_test
  
  # 打印 ANOVA 结果
  cat("ANOVA result for", score, ":\n")
  print(anova_summary)
  cat("\n")
  
  # 打印 Tukey 结果
  cat("Tukey HSD test for", score, ":\n")
  print(tukey_test)
  cat("\n\n")
  
  # 将 ANOVA 和 Tukey HSD 结果存入 final_results 表格
  # 添加 ANOVA p 值
  temp_results <- data.frame(
    Score = score,
    ANOVA_p_value = p_value
  )
  
  # 添加 Tukey HSD 结果
  tukey_df <- as.data.frame(tukey_test[[1]])
  tukey_df$Score <- score
  tukey_df$Comparison <- rownames(tukey_df)
  
  # 合并 ANOVA p 值和 Tukey HSD 结果
  final_score_results <- cbind(temp_results, tukey_df[, c("Comparison", "diff", "lwr", "upr", "p adj")])
  
  # 将结果添加到最终结果表格中
  final_results <- rbind(final_results, final_score_results)
}

# 查看最终结果
print(final_results)

cat("\nANOVA p-values for each score:\n")
for (score in score_vars) {
  cat(score, ": ", anova_results[[score]], "\n")
}



############计算均值
# 计算每个年龄组的均值和数量，并将结果存储到 mean_results 表格中
mean_results <- myData %>%
  group_by(AgeGroup) %>%
  summarize(
    Count = n(), # 每个年龄组的样本数量
    across(all_of(score_vars), mean, na.rm = TRUE) # 计算每个分数变量的均值
  )

# 查看每个年龄组的均值和数量
print(mean_results)

# 查看每个年龄组的均值
print(mean_results)

# 将均值结果加入到最终结果表格中
final_results <- final_results %>%
  left_join(mean_results, by = c("Score" = "AgeGroup"))

# 查看最终结果表格
print(final_results)


# 确保性别列的标签是因子变量
myData$性别 <- as.factor(myData$性别)

# 如果需要，创建性别组 (如果不需要，可以直接使用性别列)
myData <- myData %>%
  mutate(GenderGroup = case_when(
    性别 == "男" ~ "Male",    # 男性组
    性别 == "女" ~ "Female",  # 女性组
    TRUE ~ "Other"            # 如果有其他性别
  ))

# 创建新变量 PSQI_1，为多个变量的和
myData$PSQI_1 <- rowSums(myData[, c("PSQI_1.1", "PSQI_2.1", "PSQI_3.1", "PSQI_4.1", "PSQI_5.1", "PSQI_6.1", "PSQI_7.1")], na.rm = TRUE)
# 计算 GAD_1 的和
myData$GAD_1 <- rowSums(myData[, c("GAD-7_1.1", "GAD-7_2.1", "GAD-7_3.1", "GAD-7_4.1", "GAD-7_5.1", "GAD-7_6.1", "GAD-7_7.1")], na.rm = TRUE)
# 计算 PHQ_1 的和
myData$PHQ_1 <- rowSums(myData[, c("PHQ-9_1.1", "PHQ-9_2.1", "PHQ-9_3.1", "PHQ-9_4.1", "PHQ-9_5.1", "PHQ-9_6.1", "PHQ-9_7.1", "PHQ-9_8.1", "PHQ-9_9.1")], na.rm = TRUE)
# 计算 PSQI_2 的和
myData$PSQI_2 <- rowSums(myData[, c("PSQI_A.2", "PSQI_B.2", "PSQI_C.2", "PSQI_4.2", "PSQI_5.2", "PSQI_6.2", "PSQI_7.2")], na.rm = TRUE)
# 计算 GAD_2 的和
myData$GAD_2 <- rowSums(myData[, c("GAD-7_1.2", "GAD-7_2.2", "GAD-7_3.2", "GAD-7_4.2", "GAD-7_5.2", "GAD-7_6.2", "GAD-7_7.2")], na.rm = TRUE)
# 计算 PHQ_2 的和
myData$PHQ_2 <- rowSums(myData[, c("PHQ-9_1.2", "PHQ-9_2.2", "PHQ-9_3.2", "PHQ-9_4.2", "PHQ-9_5.2", "PHQ-9_6.2", "PHQ-9_7.2", "PHQ-9_8.2", "PHQ-9_9.2")], na.rm = TRUE)

# 加载所需的库
library(dplyr)
library(tidyr)
library(broom)

# 定义分数变量列表
score_vars <- c("PSQI_1", "GAD_1", "PHQ_1", "PSQI_2", "GAD_2", "PHQ_2")

# 用于存储 ANOVA 和 Tukey HSD 的结果
anova_results <- list()
tukey_results <- list()

# 用于存储最终输出的结果表格
final_results <- data.frame()

# 逐个检验不同分数
for (score in score_vars) {
  # ANOVA 分析，使用性别组替代年龄组
  anova_model <- aov(reformulate("GenderGroup", response = score), data = myData)
  anova_summary <- summary(anova_model)
  
  # 提取 p 值
  p_value <- anova_summary[[1]]$`Pr(>F)`[1]
  
  # 存储 ANOVA 结果
  anova_results[[score]] <- p_value
  
  # Tukey HSD 事后检验
  tukey_test <- TukeyHSD(anova_model)
  tukey_results[[score]] <- tukey_test
  
  # 打印 ANOVA 结果
  cat("ANOVA result for", score, ":\n")
  print(anova_summary)
  cat("\n")
  
  # 打印 Tukey 结果
  cat("Tukey HSD test for", score, ":\n")
  print(tukey_test)
  cat("\n\n")
  
  # 将 ANOVA 和 Tukey HSD 结果存入 final_results 表格
  # 添加 ANOVA p 值
  temp_results <- data.frame(
    Score = score,
    ANOVA_p_value = p_value
  )
  
  # 添加 Tukey HSD 结果
  tukey_df <- as.data.frame(tukey_test[[1]])
  tukey_df$Score <- score
  tukey_df$Comparison <- rownames(tukey_df)
  
  # 计算每个性别组的均值和样本数量
  group_means <- myData %>%
    group_by(GenderGroup) %>%
    summarize(
      Mean = mean(get(score), na.rm = TRUE),
      Count = n()
    )
  
  # 合并 ANOVA p 值、Tukey HSD 结果、均值和数量
  final_score_results <- cbind(temp_results, tukey_df[, c("Comparison", "diff", "lwr", "upr", "p adj")])
  final_score_results <- merge(final_score_results, group_means, by.x = "Score", by.y = "GenderGroup", all.x = TRUE)
  
  # 将结果添加到最终结果表格中
  final_results <- rbind(final_results, final_score_results)
}

# 查看最终结果
print(final_results)

cat("\nANOVA p-values for each score:\n")
for (score in score_vars) {
  cat(score, ": ", anova_results[[score]], "\n")
}


###############均值
# 计算每个性别组在每个分数变量上的均值和数量
mean_count_results <- myData %>%
  group_by(GenderGroup) %>%
  summarize(across(all_of(score_vars), list(Mean = ~ mean(.x, na.rm = TRUE), Count = ~ sum(!is.na(.x)))))

# 打印性别组的每个量表的均值和个数
cat("\nMean and Count for each score variable by Gender Group:\n")
print(mean_count_results)


### 数据准备和处理 ###
# 读取数据
myData <- read_excel("/Users/suyiyu/Desktop/4心理学科研/昆明数据网络分析/用于CLPN.xlsx", sheet = "Sheet1")  # 读取数据
colnames(myData) <- colnames(myData)  # 定义列名
myData <- na.omit(myData)  # 删除包含缺失值的行
nrow(myData)  # 查看剩下有效样本量数目

# 创建新变量 PSQI_1 为多个变量的和
myData$PSQI_1 <- rowSums(myData[, c("PSQI_1.1", "PSQI_2.1", "PSQI_3.1", "PSQI_4.1", "PSQI_5.1", "PSQI_6.1", "PSQI_7.1")], na.rm = TRUE)
myData$GAD_1 <- rowSums(myData[, c("GAD-7_1.1", "GAD-7_2.1", "GAD-7_3.1", "GAD-7_4.1", "GAD-7_5.1", "GAD-7_6.1", "GAD-7_7.1")], na.rm = TRUE)
myData$PHQ_1 <- rowSums(myData[, c("PHQ-9_1.1", "PHQ-9_2.1", "PHQ-9_3.1", "PHQ-9_4.1", "PHQ-9_5.1", "PHQ-9_6.1", "PHQ-9_7.1", "PHQ-9_8.1", "PHQ-9_9.1")], na.rm = TRUE)
myData$PSQI_2 <- rowSums(myData[, c("PSQI_A.2", "PSQI_B.2", "PSQI_C.2", "PSQI_4.2", "PSQI_5.2", "PSQI_6.2", "PSQI_7.2")], na.rm = TRUE)
myData$GAD_2 <- rowSums(myData[, c("GAD-7_1.2", "GAD-7_2.2", "GAD-7_3.2", "GAD-7_4.2", "GAD-7_5.2", "GAD-7_6.2", "GAD-7_7.2")], na.rm = TRUE)
myData$PHQ_2 <- rowSums(myData[, c("PHQ-9_1.2", "PHQ-9_2.2", "PHQ-9_3.2", "PHQ-9_4.2", "PHQ-9_5.2", "PHQ-9_6.2", "PHQ-9_7.2", "PHQ-9_8.2", "PHQ-9_9.2")], na.rm = TRUE)

### 配对 t 检验 ###
# 定义配对检验的变量对
paired_vars <- list(
  PSQI = c("PSQI_1", "PSQI_2"),
  GAD = c("GAD_1", "GAD_2"),
  PHQ = c("PHQ_1", "PHQ_2")
)

# 用于存储配对 t 检验结果的表格
paired_t_results <- data.frame()

# 对每一对变量进行配对 t 检验
for (pair in names(paired_vars)) {
  var1 <- paired_vars[[pair]][1]
  var2 <- paired_vars[[pair]][2]
  
  # 计算配对 t 检验
  t_test_result <- t.test(myData[[var1]], myData[[var2]], paired = TRUE)
  
  # 提取检验结果
  temp_result <- data.frame(
    Measure = pair,
    Mean_Diff = t_test_result$estimate,    # 均值差异
    t_value = t_test_result$statistic,     # t 值
    p_value = t_test_result$p.value        # p 值
  )
  
  # 添加到结果表格
  paired_t_results <- rbind(paired_t_results, temp_result)
}

# 输出配对 t 检验结果
print(paired_t_results)

cat("\nPaired t-test results:\n")
for (i in 1:nrow(paired_t_results)) {
  cat(paired_t_results$Measure[i], "Mean Difference:", paired_t_results$Mean_Diff[i], 
      "t-value:", paired_t_results$t_value[i], "p-value:", paired_t_results$p_value[i], "\n")
}

####对每一个问题都做一个配对t检验


# 加载 knitr 包
library(knitr)

# 创建新变量
myData$PSQI_1 <- rowSums(myData[, c("PSQI_1.1", "PSQI_2.1", "PSQI_3.1", "PSQI_4.1", "PSQI_5.1", "PSQI_6.1", "PSQI_7.1")], na.rm = TRUE)
myData$GAD_1 <- rowSums(myData[, c("GAD-7_1.1", "GAD-7_2.1", "GAD-7_3.1", "GAD-7_4.1", "GAD-7_5.1", "GAD-7_6.1", "GAD-7_7.1")], na.rm = TRUE)
myData$PHQ_1 <- rowSums(myData[, c("PHQ-9_1.1", "PHQ-9_2.1", "PHQ-9_3.1", "PHQ-9_4.1", "PHQ-9_5.1", "PHQ-9_6.1", "PHQ-9_7.1", "PHQ-9_8.1", "PHQ-9_9.1")], na.rm = TRUE)
myData$PSQI_2 <- rowSums(myData[, c("PSQI_A.2", "PSQI_B.2", "PSQI_C.2", "PSQI_4.2", "PSQI_5.2", "PSQI_6.2", "PSQI_7.2")], na.rm = TRUE)
myData$GAD_2 <- rowSums(myData[, c("GAD-7_1.2", "GAD-7_2.2", "GAD-7_3.2", "GAD-7_4.2", "GAD-7_5.2", "GAD-7_6.2", "GAD-7_7.2")], na.rm = TRUE)
myData$PHQ_2 <- rowSums(myData[, c("PHQ-9_1.2", "PHQ-9_2.2", "PHQ-9_3.2", "PHQ-9_4.2", "PHQ-9_5.2", "PHQ-9_6.2", "PHQ-9_7.2", "PHQ-9_8.2", "PHQ-9_9.2")], na.rm = TRUE)

# 定义每个问题的变量对
paired_vars <- list(
  PSQI = list(
    c("PSQI_1.1", "PSQI_A.2"), c("PSQI_2.1", "PSQI_B.2"), c("PSQI_3.1", "PSQI_C.2"),
    c("PSQI_4.1", "PSQI_4.2"), c("PSQI_5.1", "PSQI_5.2"), c("PSQI_6.1", "PSQI_6.2"), c("PSQI_7.1", "PSQI_7.2")
  ),
  GAD = list(
    c("GAD-7_1.1", "GAD-7_1.2"), c("GAD-7_2.1", "GAD-7_2.2"), c("GAD-7_3.1", "GAD-7_3.2"),
    c("GAD-7_4.1", "GAD-7_4.2"), c("GAD-7_5.1", "GAD-7_5.2"), c("GAD-7_6.1", "GAD-7_6.2"), c("GAD-7_7.1", "GAD-7_7.2")
  ),
  PHQ = list(
    c("PHQ-9_1.1", "PHQ-9_1.2"), c("PHQ-9_2.1", "PHQ-9_2.2"), c("PHQ-9_3.1", "PHQ-9_3.2"),
    c("PHQ-9_4.1", "PHQ-9_4.2"), c("PHQ-9_5.1", "PHQ-9_5.2"), c("PHQ-9_6.1", "PHQ-9_6.2"),
    c("PHQ-9_7.1", "PHQ-9_7.2"), c("PHQ-9_8.1", "PHQ-9_8.2"), c("PHQ-9_9.1", "PHQ-9_9.2")
  )
)

# 用于存储配对 t 检验结果的表格
paired_t_results <- data.frame()

# 对每一个问题进行配对 t 检验
for (measure in names(paired_vars)) {
  for (pair in paired_vars[[measure]]) {
    var1 <- pair[1]
    var2 <- pair[2]
    
    # 计算配对 t 检验
    t_test_result <- t.test(myData[[var1]], myData[[var2]], paired = TRUE)
    
    # 提取检验结果
    temp_result <- data.frame(
      Measure = measure,
      Question1 = var1,
      Question2 = var2,
      Mean_Diff = t_test_result$estimate,    # 均值差异
      t_value = t_test_result$statistic,     # t 值
      p_value = t_test_result$p.value        # p 值
    )
    
    # 添加到结果表格
    paired_t_results <- rbind(paired_t_results, temp_result)
  }
}

# 输出配对 t 检验结果为表格
kable(paired_t_results, format = "markdown")

# 如果需要保存为文件，可以使用以下代码
write.csv(paired_t_results, "/Users/suyiyu/Desktop/4心理学科研/昆明数据网络分析/paired_t_results（昆明）.csv", row.names = FALSE)

