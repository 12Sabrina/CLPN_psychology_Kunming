# ---------- 1. 程序包的安装与运行 --------------  
# 首先确保已经下载，否则利用install.packages("")进行下载
library(readxl) # 用于导入excel数据，如果不导入可用read_csv进行数据读取
library(qgraph) # 用于绘制网络图
library(bootnet) # 用于网络矩阵估计以及准确性分析
library(glasso) 

# ---------- 2. 数据读取与导入-------------------  
data1 <- read_excel("/Users/suyiyu/Desktop/4心理学科研/昆明数据网络分析/子集基线-含完整信息.xlsx") 
data2 <- read_excel("/Users/suyiyu/Desktop/4心理学科研/昆明数据网络分析/子集最终-含完整信息.xlsx") 

# ---------- 3. 建立网络结构图-------------------  
# 参数设置
groups <- c(rep("PSQI", 7), rep("GAD", 7), rep("PHQ", 9))   
legend_labels <- c("Subjective sleep quality",  
                   "Sleep latency",  
                   "Sleep duration",  
                   "Sleep efficiency",  
                   "Sleep disturbance",  
                   "Use of sleep medication",  
                   "Daytime dysfunction",  
                   "Nervousness",  
                   "Uncontrollable worry",  
                   "Excessive Worry",  
                   "Trouble relaxing",  
                   "Restlessness",  
                   "Irritability",  
                   "Feeling afraid",  
                   "Anhedonia",   
                   "Depressed mood",  
                   "Sleep disturbance",  
                   "Fatigue",  
                   "Appetite disturbance",  
                   "Low self-esteem",  
                   "Concentration difficulty",  
                   "Psychomotor agitation/Retardation",  
                   "Suicidal ideation")  

labels <- c("S1", "S2", "S3", "S4", "S5", "S6", "S7",  
            "A1", "A2", "A3", "A4", "A5", "A6", "A7",  
            "D1", "D2", "D3", "D4", "D5", "D6", "D7",  "D8", "D9") 

node_colors <- c(rep("#428AC9", 7), rep("#FFCC4F", 7), rep("#F37E78", 9))  
legend_colors <- c(rep("#428AC9", 7), rep("#FFCC4F", 7), rep("#F37E78", 9))  # 定义图例颜色  

Names <- c("S1", "S2", "S3", "S4", "S5", "S6", "S7",  
           "A1", "A2", "A3", "A4", "A5", "A6", "A7",  
           "D1", "D2", "D3", "D4", "D5", "D6", "D7", "D8", "D9") 

# glasso模型计算
# 计算相关性矩阵  
cor_matrix1 <- cor_auto(data1)   
cor_matrix2 <- cor_auto(data2)   

# 使用 bootnet 包中的 estimateNetwork 函数自动选择最优的 rho 并生成网络矩阵
# 使用指定的 EBIC 超参数 (gamma) 重新估计网络
network1 <- estimateNetwork(data1, default = "EBICglasso", tuning = 0.25)
network2 <- estimateNetwork(data2, default = "EBICglasso", tuning = 0.25)

# 提取生成的网络矩阵
precision_matrix1 <- network1$graph  
precision_matrix2 <- network2$graph

# 使用 qgraph 绘图  
output_path1 <- "/Users/suyiyu/Desktop/4心理学科研/昆明数据网络分析/昆明T1.png" 
png(filename = output_path1, width = 1200, height = 800)  # 扩大图片大小，方便布局调整

# 设置边的颜色
edge_colors <- ifelse(precision_matrix1 > 0, "#129392", "#c45a5a")

# 绘制网络图，留出右边空白用于图例
graph1 <- qgraph(precision_matrix1,   
                 groups = groups,   
                 minimum = 0.05,   
                 cut = 0.05,   
                 vsize = 5,  
                 legend = FALSE,    # 禁用默认图例
                 borders = TRUE,   
                 layout = "spring",  
                 palette = "pastel",  
                 label.cex = 1.2,  
                 height = 5,   
                 width = 8,         # 将图形宽度调整小一些，留出右侧空白
                 labels = Names,      
                 mar = c(4, 4, 4, 10),  # 增大右边边距（12），为图例留空间
                 color = node_colors,  
                 edge.color = edge_colors)

# 在图像右侧添加图例
legend(x = "topright",            # 图例位置
       inset = c(0, 0.04),        # 调整图例与图像的相对距离
       legend = legend_labels,   # 图例内容
       col = legend_colors,      # 图例颜色
       y.intersp = 1.5,          # 调整图例行间距
       pch = 19,                 # 图例形状
       cex = 1.2,                # 图例字体大小
       bty = "n")                # 去掉图例边框

dev.off()


Layout<-averageLayout(network1)
output_path2 <- "/Users/suyiyu/Desktop/4心理学科研/昆明数据网络分析/昆明T2.png"  
png(filename = output_path2, width = 1200, height = 800 )  # 扩大图片大小，方便布局调整
# 计算边的颜色
edge_colors <- ifelse(precision_matrix2 > 0, "#129392", "#c45a5a")
# 使用 qgraph 绘制网络图
graph2 <- qgraph(precision_matrix2,   
                 groups = groups,   
                 minimum = 0.05,   
                 cut = 0.05,   
                 vsize = 5,  
                 legend = FALSE,    # 禁用默认图例
                 borders = TRUE,   
                 layout = Layout,  
                 palette = "pastel",  
                 label.cex = 1.2,  
                 height = 5,   
                 width = 8,         # 将图形宽度调整小一些，留出右侧空白
                 labels = Names,      
                 mar = c(4, 4, 4, 10),  # 增大右边边距（12），为图例留空间
                 color = node_colors,  
                 edge.color = edge_colors)

# 不添加图例

dev.off()

#------------------------分割线-----------------------------------------

# result中统计
# 计算大于零的边数
positive_edges1 <- sum(precision_matrix1 > 0) / 2  # 除以2是因为矩阵是对称的
# 计算总边数
total_edges1 <- nrow(precision_matrix1) * (ncol(precision_matrix1) - 1) / 2
# 计算大于零的边的比例
ratio_edges1 <- paste0(positive_edges1, "/", total_edges1)
# 计算平均权值（仅计算大于零的权值）
mean_weight1 <- mean(precision_matrix1[precision_matrix1 > 0])

# 网络2中操作相同
positive_edges2 <- sum(precision_matrix2 > 0) / 2
total_edges2 <- nrow(precision_matrix2) * (ncol(precision_matrix2) - 1) / 2
ratio_edges2 <- paste0(positive_edges2, "/", total_edges2)
mean_weight2 <- mean(precision_matrix2[precision_matrix2 > 0])

cat("网络1（基线）大于零的边的比例：", ratio_edges1, "\n")
cat("网络1（基线）大于零的边的平均权值：", mean_weight1, "\n\n")
cat("网络2（最终）大于零的边的比例：", ratio_edges2, "\n")
cat("网络2（最终）大于零的边的平均权值：", mean_weight2, "\n")

<!-- > cat("网络1（基线）大于零的边的比例：", ratio_edges1, "\n") -->
  <!-- 网络1（基线）大于零的边的比例： 132/253  -->
  <!-- > cat("网络1（基线）大于零的边的平均权值：", mean_weight1, "\n\n") -->
  <!-- 网络1（基线）大于零的边的平均权值： 0.08038506  -->
  
  <!-- > cat("网络2（最终）大于零的边的比例：", ratio_edges2, "\n") -->
  <!-- 网络2（最终）大于零的边的比例： 124/253  -->
  <!-- > cat("网络2（最终）大于零的边的平均权值：", mean_weight2, "\n") -->
  <!-- 网络2（最终）大于零的边的平均权值： 0.08579681  -->
  
  #---------- 4. 网络推断分析：计算中心指标-------
output_path <- "D:\\BNU\\科研助理\\1011\\杭州-关于性别\\尾节点\\男_EI.png" 
png(filename = output_path, width = 800, height = 600) 
qgraph::centralityPlot(network1, include = c("ExpectedInfluence", "Strength", "Closeness","Betweenness"),scale = "z-scores", orderBy="ExpectedInfluence", labels = labels)
dev.off()

output_path <- "D:\\BNU\\科研助理\\1011\\杭州-关于性别\\尾节点\\女_EI.png" 
png(filename = output_path, width = 800, height = 600) 
qgraph::centralityPlot(network2, include = c("ExpectedInfluence", "Strength", "Closeness","Betweenness"),scale = "z-scores", orderBy="ExpectedInfluence", labels = labels)
dev.off()


#---------- 5. 网络结构的准确性分析-------------
####(1) 计算边线的Bootstrap置信区间
output_path <- "D:\\BNU\\科研助理\\1011\\杭州-关于性别\\基线\\男-置信区间.png" 
png(filename = output_path, width = 800, height = 600) 
Results1 <- bootnet(network1, statistics=c("ExpectedInfluence", "strength","closeness","betweenness","edge"), nBoots = 1000, nCores = 5) 
plot(Results1, labels = FALSE, order = "sample")
dev.off()

output_path <- "D:\\BNU\\科研助理\\1011\\T2置信区间.png" 
png(filename = output_path, width = 800, height = 600) 
Results2 <- bootnet(network2, statistics=c("ExpectedInfluence", "strength","closeness","betweenness","edge"), nBoots = 1000, nCores = 5) 
plot(Results2, labels = FALSE, order = "sample")
dev.off()

####(2) 检验节点或边线之间的差异
output_path <- "D:\\BNU\\科研助理\\1011\\T1节点差异.png" 
png(filename = output_path, width = 800, height = 800) 
plot(Results1, "ExpectedInfluence", plot = "difference")#分析节点在EI上的差异检验
dev.off()
output_path <- "D:\\BNU\\科研助理\\1011\\T2节点差异.png" 
png(filename = output_path, width = 800, height = 800) 
plot(Results2, "ExpectedInfluence", plot = "difference")#分析节点在EI上的差异检验
dev.off()

output_path <- "D:\\BNU\\科研助理\\1011\\T1边线差异.png" 
png(filename = output_path, width = 800, height = 800) 
plot(Results1, "edge", plot = "difference", onlyNonZero = TRUE, order = "sample")#边线的差异检验
dev.off()
output_path <- "D:\\BNU\\科研助理\\1011\\T2边线差异.png" 
png(filename = output_path, width = 800, height = 800) 
plot(Results2, "edge", plot = "difference", onlyNonZero = TRUE, order = "sample")#边线的差异检验
dev.off()

####(3) 检验节点在中心指标的稳定性
Results1 <- bootnet(network1, statistics=c("ExpectedInfluence", "strength","closeness","betweenness"), nBoots = 1000, nCores = 5, type = "case") 
plot(Results1 ,statistics=c("ExpectedInfluence", "strength","closeness","betweenness"))#节点在中心指标的稳定性
corStability(Results1)#Compute CS-coefficients               

Results2 <- bootnet(network2, statistics=c("ExpectedInfluence", "strength","closeness","betweenness"), nBoots = 1000, nCores = 8, type = "case") 
plot(Results2 ,statistics=c("ExpectedInfluence", "strength","closeness","betweenness"))#节点在中心指标的稳定性
corStability(Results2)#Compute CS-coefficients


#---------- 6. 组比较-------------
library(networktools)
library(NetworkComparisonTest)

NCT <- NCT(network1,network2, it=1000, weighted=TRUE, binary.data = FALSE, paired = FALSE, test.edges=TRUE,edges="ALL",
           test.centrality=TRUE, nodes="all")

plot(NCT, what="network")
plot(NCT, what="strength")
plot(NCT, what="edge")

summary(NCT)

