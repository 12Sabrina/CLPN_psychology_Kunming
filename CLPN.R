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

#myData <- subset(myData, 性别 == '男') #要不要筛选年龄
#myData <- myData[myData$Age >= 12 & myData$Age <= 25, ] #年龄范围
myData <- myData[, !(names(myData) %in% c("Age", "性别","文化程度","Professionalactivity","编号"))]

nrow(myData) 
# 检查数据结构
str(myData)  # 检查数据类型
# 确保所有列都是数值型
myData <- as.data.frame(lapply(myData, as.numeric))
# 再次检查数据结构
str(myData)

labels <- c("S1", "S2", "S3", "S4", "S5", "S6", "S7",  
            "A1", "A2", "A3", "A4", "A5", "A6", "A7",  
            "D1", "D2", "D3", "D4", "D5", "D6", "D7", "D8", "D9")#设置标签

longlegend <- c("S1: Subjective sleep quality",  
                   "S2: Sleep latency",  
                   "S3: Sleep duration",  
                   "S4: Sleep efficiency",  
                   "S5: Sleep disturbance",  
                   "S6: Use of sleep medication",  
                   "S7: Daytime dysfunction",  
                   "A1: Nervousness",  
                   "A2: Uncontrollable worry",  
                   "A3: Excessive Worry",  
                   "A4: Trouble relaxing",  
                   "A5: Restlessness",  
                   "A6: Irritability",  
                   "A7: Feeling afraid",  
                   "D1: Anhedonia",   
                   "D2: Depressed mood",  
                   "D3: Sleep disturbance",  
                   "D4: Fatigue",  
                   "D5: Appetite disturbance",  
                   "D6: Low self-esteem",  
                   "D7: Concentration difficulty",  
                   "D8: Psychomotor agitation",  
                   "D9: Suicidal ideation") 
                #定义长标签
brieflegend <- c("S1", "S2", "S3", "S4", "S5", "S6", "S7",  
           "A1", "A2", "A3", "A4", "A5", "A6", "A7",  
           "D1", "D2", "D3", "D4", "D5", "D6", "D7", "D8", "D9") 
                #定义短标签(没有修改) 

###运算模型###
k <- 23  # 节点个数
adjMat <- matrix(0, k, k)  # 构建空白矩阵
rsquarelist <- rep(0, k)

for (i in 1:k){
  set.seed(100)
  lassoreg <- cv.glmnet(as.matrix(myData[,1:k]), myData[,(k+i)], 
                        family = "gaussian", alpha = 1, standardize=TRUE)
  lambda <- lassoreg$lambda.min 
#  rsquare[i] <- lassoreg$glmnet.fit$dev.ratio[which(lassoreg$lambda == lambda)]
  adjMat[1:k,i] <- coef(lassoreg, s = lambda, exact = FALSE)[2:(k+1)]
}

# > lambda   [1] 0.007674886

# 检查结果
adjMat

###分类症状群###
groups <- c(rep("PSQI", 7), rep("GAD", 7), rep("PHQ", 9))



###动态网络可视化-去除自回归模型###
node_colors <- c(rep("#6AADED", 7), rep("#FFD980", 7), rep("#F79B95", 9))
legend_colors <- c(rep("#6AADED", 7), rep("#FFD980", 7), rep("#F79B95", 9))

adjMat2 <- adjMat  
diag(adjMat2) <- 0  

# 计算边的颜色
edge_colors <- ifelse(adjMat2 > 0, "#129392", "#c45a5a")

jpeg("/Users/suyiyu/Desktop/4心理学科研/昆明数据网络分析/Result/网络 总体.jpg", width=12, height=8, res=800, units="in")   
layout(mat = matrix(c(1, 2), 1, 2), widths = c(3.5, 1.8))  
# 确保将 node_colors 作为 colors 参数传入  
g <- qgraph(adjMat2, groups=groups, layout= "spring", labels = labels, minimum=0.05, vsize=6, legend=FALSE, borders=TRUE, palette="pastel", label.cex=1.5, color=node_colors, edge.color = edge_colors)  

plot.new()  
par(mar = rep(0, 4))  
legend(x = "center", inset = c(0.2, 0.1), bty = "n", legend = longlegend, col=legend_colors, y.intersp = 1.7, pch = 19, cex = 1) # 调整图例的显示  
dev.off()



  #each variable on (1) all others at previous timepoint (CL paths only)
  #and (2) based on only other construct(s) at previous timepoint 
library(lavaan) #in case you didn't load it earlier

pred0 <- rep(0, k) #set up empty vectors to hold predictability coefficients
pred1 <- rep(0, k) 
pred2 <- rep(0, k)

for (i in 1:k){  #loop through each variable
  name.i <- names(myData)[k+1] #what is the name of the DV
  group.i <- groups[i] #what construct does the DV belong to
  include.mod0 <- names(myData)[1:k] #include self at previous time point
  include.mod1 <- names(myData)[1:k][-i] #exclude self at previous time point
  include.mod2 <- names(myData)[1:k][groups != group.i] #include predictors belonging to same construct
  betas.mod0 <- adjMat[1:k,i]     #fix regression coefficients to the ones obtained by glmnet
  betas.mod1 <- adjMat[1:k,i][-i] 
  betas.mod2 <- adjMat[1:k,i][groups != group.i]
  mod0 <- paste(name.i, " ~ ", paste(paste(betas.mod0,'*', include.mod0, sep = ""), collapse = "+")) 
  mod1 <- paste(name.i, " ~ ", paste(paste(betas.mod1,'*', include.mod1, sep = ""), collapse = "+")) 
  mod2 <- paste(name.i, " ~ ", paste(paste(betas.mod2,'*', include.mod2, sep = ""), collapse = "+")) 
  fit0 <- sem(mod0, sample.cov = cor(myData), sample.nobs = nrow(myData)) #fit model with subset of predictors to get r-square
  pred0[i] <- inspect(fit0, "rsquare")
  fit1 <- sem(mod1, sample.cov = cor(myData), sample.nobs = nrow(myData)) #fit model with subset of predictors to get r-square
  pred1[i] <- inspect(fit1, "rsquare")
  fit2 <- sem(mod2, sample.cov = cor(myData), sample.nobs = nrow(myData)) #fit model with subset of predictors to get r-square
  pred2[i] <- inspect(fit2, "rsquare")
}  

pred0
pred1
pred2

#nodewise influence: sum squared outgoing regression paths/node
infl0 <- apply(adjMat^2, 1, sum) #all outgoing nodes including AR
infl1 <- apply(adjMat2^2, 1, sum) #all outgoing nodes excluding AR

adjMat3 <- adjMat2 #adjMat3 sets paths within the same construct to 0
adjMat3[groups[row(adjMat3)] == groups[col(adjMat3)]] <- 0
infl2 <- apply(adjMat3^2, 1, sum) #rows = T1 predictors; columns = T2 DVs

infl0
infl1
infl2



#预测性可视化: 
# 先对 pred1 和 infl1 按值降序排序，并对标签和颜色进行相应调整
sorted_indices_pred <- order(pred1, decreasing = TRUE)  # 对 pred1 按降序排序，返回排序后的索引
sorted_indices_infl <- order(infl1, decreasing = TRUE)  # 对 infl1 按降序排序，返回排序后的索引

# 根据排序后的顺序调整标签、数据和颜色
pred1_sorted <- pred1[sorted_indices_pred]
infl1_sorted <- infl1[sorted_indices_infl]
labels_pred_sorted <- labels[sorted_indices_pred]
labels_infl_sorted <- labels[sorted_indices_infl]
legend_colors_pred_sorted <- legend_colors[sorted_indices_pred]
legend_colors_infl_sorted <- legend_colors[sorted_indices_infl]

# 预测性可视化
jpeg("/Users/suyiyu/Desktop/4心理学科研/昆明数据网络分析/Result/predict 总体.jpg", width=10, height=6, res=800, units="in")  # 增大图像宽度
layout(mat = matrix(c(1, 2, 3, 3), 2, 2), widths = c(1, 1)) # 设置多个图像布局
par(mar = c(2, 6, 0, 0), las = 1) # 增加左边距

# 第一个条形图，按 in-predictability 从高到低排序

# 第二个条形图，按 out-predictability 从高到低排序
barplot(rev(infl1_sorted), horiz = TRUE, names.arg = rev(labels_infl_sorted),
        col = rev(legend_colors_infl_sorted), space = 0.5, cex.names = 0.8, 
        width = 1.5,  # 调整条形宽度
        ylab = "out-predictability")
barplot(rev(pred1_sorted), horiz = TRUE, names.arg = rev(labels_pred_sorted),
        col = rev(legend_colors_pred_sorted), space = 0.5, cex.names = 0.8, 
        width = 1.5,  # 调整条形宽度
        ylab = "in-predictability")
# 新建空白图像用于图例
plot.new()
# 添加图例，顺序为从上到下 1 到 5
legend(x = "center", inset = c(0, 0), bty = "n", fill = legend_colors,  # 不反转颜色
       legend = longlegend, cex = 1.1) # 保持默认顺序，显示 1 到 5
dev.off()

# 显示结果中预测性最高的值
# 提取 pred1 中最高和最低的值及其对应的节点标签
max_pred1_value <- max(pred1)
max_pred1_node <- labels[which.max(pred1)]
min_pred1_value <- min(pred1)
min_pred1_node <- labels[which.min(pred1)]
max_infl1_value <- max(infl1)
max_infl1_node <- labels[which.max(infl1)]
min_infl1_value <- min(infl1)
min_infl1_node <- labels[which.min(infl1)]

# 输出最高和最低的 pred1 值及其对应的节点
cat("Highest pred1 value is:", max_pred1_value, "at node:", max_pred1_node, "\n")
cat("Lowest pred1 value is:", min_pred1_value, "at node:", min_pred1_node, "\n")
# 输出最高和最低的 infl1 值及其对应的节点
cat("Highest infl1 value is:", max_infl1_value, "at node:", max_infl1_node, "\n")
cat("Lowest infl1 value is:", min_infl1_value, "at node:", min_infl1_node, "\n")


###中心化结果###
output_path <- "/Users/suyiyu/Desktop/4心理学科研/昆明数据网络分析/Result/中心性估计 总体.png" 
png(filename = output_path, width = 800, height = 600) 
centrality_metrics <- qgraph::centralityPlot(g, include = c("OutExpectedInfluence","InExpectedInfluence"),scale = "z-scores", orderBy="OutExpectedInfluence")
dev.off()


