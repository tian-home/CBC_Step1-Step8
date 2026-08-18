library(ggplot2)
library(dplyr)
library(tidyr)
library(cluster)   # 用于聚类分析
library(factoextra) # 用于美化聚类散点图

# ----------------------------------------------------------------------
# 1. 执行 K-Means 聚类 (基于 100 人的 9 个 Beta 效用特征)
# ----------------------------------------------------------------------
# 实现了基于 HB-MNL 模型导出的 100 位受访者个体偏好系数（Beta 值），使用 K-Means 聚类算法将其划分为 3 个不同的消费者细分群体（Segments），并将人群标签回填到数据表中。

set.seed(123) # 设置随机种子，保证结果可复现

# 1.0 导入betas数据
individual_betas <- read.csv("Rbetas.csv", header = TRUE) # 导入Rbeatas
head(individual_betas)

# 1.1 提取特征矩阵 (排除 ID 列)
beta_matrix <- individual_betas[, -1]
write.csv(beta_matrix, "DataProcessing/S5-1.1_beta_matrix_100x8.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 1.2 设定划分为 3 个人群 (k = 3)
kmeans_fit <- kmeans(beta_matrix, centers = 3, nstart = 25)

# 1.3 将聚类标签（Cluster 1, 2, 3）拼回到原始矩阵和重要性数据框中
individual_betas$Segment <- factor(kmeans_fit$cluster, labels = c("Segment 1", "Segment 2", "Segment 3"))
write.csv(individual_betas, "DataProcessing/S5-1.3_individual_betas_100x9.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 1.4 将刚算好的人群标签同步复制到属性重要性数据框（importance_df）中。这样后续可以直接按人群分组（例如按 Segment 进行 group_by），计算并对比不同人群对“续航”、“品牌”、“价格”的关注度差异。
importance_df$Segment    <- individual_betas$Segment
write.csv(importance_df, "DataProcessing/S5-1.4_importance_df_100x17.csv", row.names = FALSE, fileEncoding = "UTF-8")

# ----------------------------------------------------------------------
# 2. 计算各人群的人数占比与属性重要性均值
# ----------------------------------------------------------------------
# 目的：实现了对聚类结果的人群画像（Profiling）与市场规模汇总。
# 它的核心目的，是计算刚刚划分出来的各个细分人群（Segment 1/2/3）各占多少人（市场份额），以及不同人群在做出购买决策时，分别最看重哪个属性（电池、价格还是品牌）。

# 2.1 聚类
segment_summary <- importance_df %>%
  group_by(Segment) %>%
  summarise(
    Count = n(),
    Share_Pct = round(n() / nrow(importance_df) * 100, 1),
    Avg_Imp_Battery = round(mean(Imp_Battery), 1),
    Avg_Imp_Price   = round(mean(Imp_Price), 1),
    Avg_Imp_Brand   = round(mean(Imp_Brand), 1)
  )

print("=== 各细分人群占比与决策权重汇总 ===")
print(segment_summary)
write.csv(segment_summary, "DataProcessing/S5-2_segment_summary_3x6.csv", row.names = FALSE, fileEncoding = "UTF-8")


# 2.2 关于K值
# 判断逻辑：观察折线图的“拐点”（Elbow）。如果拐点明显出现在 $K=2$ 处，说明设为 centers = 2 才是最稳健的分类。

# 评估 1 到 6 个聚类的手肘图
fviz_nbclust(beta_matrix, kmeans, method = "wss") +
  labs(title = "最佳 K 值评估 (Elbow Method)")

# 图示观察最佳K值
fviz_nbclust(beta_matrix, kmeans, method = "silhouette") +
  labs(title = "最佳 K 值评估 (Silhouette Method)")

# # 2.3 自定义K值聚类特点不明显时，直接基于“属性重要性（Importance）”重新聚类（最符合业务逻辑），如果你做市场细分的商业目标是识别“看重价格的人” vs “看重续航的人” vs “看重品牌的人”，直接对 importance_df 进行聚类效果会更好、区分度会大幅提升
# # 1. 提取重要性特征矩阵 (排除 ID 列)
# # 1. 提取重要性特征矩阵 (排除 ID 列)
# imp_matrix <- importance_df[, c("Imp_Battery", "Imp_Price", "Imp_Brand")]
# 
# # 2. 设定划分为 3 个人群 (centers = 3)
# set.seed(123)
# kmeans_imp <- kmeans(imp_matrix, centers = 3, nstart = 25)
# 
# # 3. 将新的聚类标签回填（对应 3 个人群）
# importance_df$Segment_New <- factor(
#   kmeans_imp$cluster, 
#   labels = c("Segment 1", "Segment 2", "Segment 3")
# )
# 
# # 4. 重新查看汇总差异
# segment_summary_new <- importance_df %>%
#   group_by(Segment_New) %>%
#   summarise(
#     Count = n(),
#     Share_Pct = round(n() / nrow(importance_df) * 100, 1),
#     Avg_Imp_Battery = round(mean(Imp_Battery), 1),
#     Avg_Imp_Price   = round(mean(Imp_Price), 1),
#     Avg_Imp_Brand   = round(mean(Imp_Brand), 1)
#   )
# print(segment_summary_new)



# ----------------------------------------------------------------------
# 3. 绘制 2D 主成分聚类散点图 (PCA Cluster Plot)
# ----------------------------------------------------------------------
# 1. 2D散点图
# 设定x,y轴，在 fviz_cluster() 中添加 axes = c(1, 3) 参数，指定将第 1 主成分映射到 X 轴、第 3 主成分映射到 Y 轴即可。
p_cluster_pca <- fviz_cluster(
  kmeans_fit, 
  data = beta_matrix,
  axes = c(1, 3), # 👈 关键修改：指定绘制 PC1 (X轴) 与 PC3 (Y轴)
  geom = "point",
  ellipse.type = "convex", # 绘制包围凸包
  palette = c("#1f77b4", "#ff7f0e", "#2ca02c"),
  ggtheme = theme_minimal()
) +
  labs(
    title = "受访者偏好空间聚类图 (Customer Preference Segmentation)",
    subtitle = "基于 HB-MNL 个体 Beta 值的 2D PCA 降维投影 (PC1 vs PC3)",
    x = "主成分 1 (偏好维度 A)",
    y = "主成分 3 (偏好维度 C)" # 👈 修改 Y 轴标签对应 PC3
  ) +
  theme(plot.title = element_text(face = "bold", size = 14))

print(p_cluster_pca)



# ----------------------------------------------------------------------
# 4. 绘制人群决策特征对比堆叠图 (Stacked Bar Chart)
# ----------------------------------------------------------------------
# 转为长图表格式供 ggplot 使用
# 将细分人群的汇总数据转化为长格式（Long Format），并绘制一张堆叠柱状图（Stacked Bar Chart），用于在 PPT 或报告中直观对比各个消费者人群在“续航”、“价格”与“品牌”上的决策权重分布（人群画像）。

segment_long <- segment_summary %>%
  select(Segment, Share_Pct, Avg_Imp_Battery, Avg_Imp_Price, Avg_Imp_Brand) %>%
  pivot_longer(cols = starts_with("Avg_Imp"), names_to = "Attribute", values_to = "Importance") %>%
  mutate(
    Attribute = case_when(
      Attribute == "Avg_Imp_Battery" ~ "续航 (Battery)",
      Attribute == "Avg_Imp_Price"   ~ "价格 (Price)",
      Attribute == "Avg_Imp_Brand"   ~ "品牌 (Brand)"
    )
  )
write_xlsx(segment_long, "DataProcessing/S5-4.1_segment_long_9x4.xlsx")


p_segment_profile <- ggplot(segment_long, aes(x = Segment, y = Importance, fill = Attribute)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_text(aes(label = paste0(Importance, "%")), 
            position = position_stack(vjust = 0.5), color = "white", fontface = "bold") +
  scale_fill_manual(values = c("续航 (Battery)" = "#1f77b4", "价格 (Price)" = "#ff7f0e", "Brand" = "#2ca02c")) +
  labs(
    title = "各细分人群决策驱动要素对比 (Segment Profile)",
    subtitle = "柱体上方数字代表该人群在总体样本中的占比",
    x = "细分人群 (Segment)",
    y = "属性重要性占比 (%)",
    fill = "决策属性"
  ) +
  theme_bw() +
  theme(plot.title = element_text(face = "bold", size = 13))

# 打印显示图表
print(p_segment_profile)









