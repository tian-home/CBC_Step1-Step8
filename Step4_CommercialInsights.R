library(ggplot2)
library(dplyr)
library(tidyr)
library(writexl)


# ----------------------------------------------------------------------
# 1. 计算每个受访者的属性极差（Range）与属性相对重要性（Importance）
# ----------------------------------------------------------------------
# 作用是为还原了零和约束（Zero-sum Coding）后的个体效用矩阵（individual_betas）重新赋予具有明确商业含义的列名。在数据结构上，它将原本抽象的数字列名（如 V1, V2, ...）重命名为 1 列 ID + 8 个属性水平效用（Part-worth Utilities），总共 9 列。
# individual_betas 列名假设为: ID, Brand_1, Brand_2, Brand_3, Battery_1, Battery_2, Price_1, Price_2, Price_3

individual_betas <- read.csv("Rbetas.csv", header = TRUE) # 导入Rbeatas
head(individual_betas)

colnames(individual_betas) <- c(
  "ID",
  "Brand_1", "Brand_2", "Brand_3",
  "Battery_1", "Battery_2",
  "Price_1", "Price_2", "Price_3"
)
write.csv(individual_betas, "DataProcessing/S4-1.1_individual_betas_100x9.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 目的：实现了联合分析（Conjoint Analysis）中最核心的商业指标之一——个体层面的属性相对重要性（Individual-Level Relative Importance）计算。
# 采用标准的极差法（Range-based Method），量化每个属性（品牌、电池、价格）在决定受访者购买选择时所占的权重占比（三者加总恒等于 100%）。

importance_df <- individual_betas %>%
  rowwise() %>%
  mutate(
    # 计算每个属性在个体层面的 Max - Min 极差
    range_Brand   = max(c_across(Brand_1:Brand_3)) - min(c_across(Brand_1:Brand_3)),
    range_Battery = max(c_across(Battery_1:Battery_2)) - min(c_across(Battery_1:Battery_2)),
    range_Price   = max(c_across(Price_1:Price_3)) - min(c_across(Price_1:Price_3)),
    
    total_range   = range_Brand + range_Battery + range_Price,
    
    # 转化为百分比重要性
    Imp_Brand   = range_Brand / total_range * 100,
    Imp_Battery = range_Battery / total_range * 100,
    Imp_Price   = range_Price / total_range * 100
  ) %>%
  ungroup()

write.csv(importance_df, "DataProcessing/S4-1.1.2_importance_df_100x16.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 计算群体平均属性重要性
# 目的：是将上一步算出的个体层面属性重要性（importance_df）汇总为全人群的平均属性重要性（Overall Average Importance），并对数值进行格式化与标签拼接，为后续打印输出及 ggplot2 图表绘制做准备。
mean_importance <- data.frame(
  Attribute = c("Battery", "Price", "Brand"),
  Importance = c(
    mean(importance_df$Imp_Battery),
    mean(importance_df$Imp_Price),
    mean(importance_df$Imp_Brand)
  )
) %>%
  mutate(
    Importance = round(Importance, 1),
    Label = paste0(Attribute, "\n", Importance, "%")
  )

print("=== 属性相对重要性 (Attribute Importance) ===")
print(mean_importance)

write.csv(mean_importance, "DataProcessing/S4-1.1.3_mean_importance_3x3.csv", row.names = FALSE, fileEncoding = "UTF-8")


# ----------------------------------------------------------------------
# 2. 绘制商业级属性重要性环形图 (Donut Chart)
# ----------------------------------------------------------------------
ggplot(mean_importance, aes(x = 2, y = Importance, fill = Attribute)) +
  geom_bar(stat = "identity", width = 1, color = "white", size = 1.5) +
  coord_polar(theta = "y") +
  xlim(0.5, 2.5) +
  geom_text(
    aes(label = paste0(Importance, "%")),
    position = position_stack(vjust = 0.5),
    color = "white",
    fontface = "bold",
    size = 5
  ) +
  scale_fill_manual(values = c("Battery" = "#1f77b4", "Price" = "#ff7f0e", "Brand" = "#2ca02c")) +
  labs(
    title = "消费者购买决策驱动要素占比 (Attribute Importance)",
    subtitle = "基于 Hierarchical Bayesian (HB-MNL) 个体偏好估计",
    fill = "产品属性"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5, margin = margin(b = 5)),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray30", margin = margin(b = 15)),
    legend.position = "right",
    legend.title = element_text(face = "bold")
  )


# ----------------------------------------------------------------------
# 3. 市场份额模拟器（Market Share Simulator）
# 商业报告中最关键的产出是“如果推出某种配置的产品，能拿多少市场份额”。
# 这里采用经典的 First Choice (首选模型) 以及 Share of Preference (Logit 概率平滑模型) 两种规则进行模拟：
# ----------------------------------------------------------------------

# 3.1 市场份额模拟函数 (Market Simulator)
# ----------------------------------------------------------------------

# 目的：实现了离散选择模型中最核心、最具商业价值的工具——市场份额模拟器（Market Simulator）。
# 它的本质是一个 “What-If” 假设分析引擎。输入假想的竞品配置组合（如：“我们的新方案” vs “竞品 A” vs “竞品 B”），它能利用前面导出的个体 Beta 矩阵（individual_betas），预测出各个产品在真实市场中的预测市场份额（Market Share）。
# 定义竞品市场格局 (例如 3 款竞品放在同一市场中竞争)
# 每个竞品用向量表示其对应的 Level 序号: c(Brand_Level, Battery_Level, Price_Level)

simulate_market <- function(products_list, betas_df) {
  # products_list: 包含各个竞品配置的列表
  # betas_df: individual_betas 数据框
  
  n_individuals <- nrow(betas_df)
  n_products <- length(products_list)
  
  # 用于存储每个人对每个竞品的总 Utility 矩阵 (n_persons x n_products)
  utility_matrix <- matrix(0, nrow = n_individuals, ncol = n_products)
  
  for (i in 1:n_products) {
    p <- products_list[[i]]
    brand_col   <- paste0("Brand_", p[1])
    battery_col <- paste0("Battery_", p[2])
    price_col   <- paste0("Price_", p[3])
    
    # 每个人对产品 i 的总 Utility = 品牌效用 + 续航效用 + 价格效用
    utility_matrix[, i] <- betas_df[[brand_col]] + betas_df[[battery_col]] + betas_df[[price_col]]
  }
  
  # 算法 A: First Choice Rule (硬选择：每个人选择 U 最大的那个产品)
  first_choice_wins <- max.col(utility_matrix, ties.method = "random")
  first_choice_shares <- table(factor(first_choice_wins, levels = 1:n_products)) / n_individuals * 100
  
  # 算法 B: Share of Preference / Logit Rule (概率选择：Softmax 转换)
  exp_u <- exp(utility_matrix)
  prob_matrix <- exp_u / rowSums(exp_u)
  share_of_preference <- colMeans(prob_matrix) * 100
  
  # 汇总输出
  results <- data.frame(
    Product = names(products_list),
    First_Choice_Share = round(as.numeric(first_choice_shares), 2),
    Logit_Preference_Share = round(share_of_preference, 2)
  )
  
  return(results)
}

# 3.2 商业模拟测试：假设当前市场有 3 款产品在竞争
# ----------------------------------------------------------------------
# 展示了市场模拟器最核心的商业应用手法——“What-If” 敏感性分析（Sensitivity Analysis）与定价策略实验。
# 它的核心逻辑是通过对比“基准场景（基准定价）”与“调整场景（降价促销）”，量化评估价格变动对本品及竞品市场份额的拉动效应。
# 竞品配置定义: c(Brand, Battery, Price)
# Brand: 1=A, 2=B, 3=C
# Battery: 1=1Day, 2=7Days
# Price: 1=1000, 2=2000, 3=3000

market_scenario <- list(
  "竞品 1 (Brand A, 7Days, 2000元)" = c(1, 2, 2),
  "竞品 2 (Brand B, 1Day,  1000元)" = c(2, 1, 1),
  "本品新品 (Brand C, 7Days, 2000元)" = c(3, 2, 2)
)

# 运行模拟器
simulation_results_1 <- simulate_market(market_scenario, individual_betas)

print("=== 市场份额模拟预测结果 (Market Share Simulation) ===")
print(simulation_results_1)

write.csv(simulation_results_1, "DataProcessing/S4-3.2_simulation_results_1.csv", row.names = FALSE, fileEncoding = "UTF-8")


market_scenario <- list(
  "竞品 1 (Brand A, 7Days, 2000元)" = c(1, 2, 2),
  "竞品 2 (Brand B, 1Day,  1000元)" = c(2, 1, 1),
  "本品新品 (Brand C, 7Days, 1000元)" = c(3, 2, 1)
)

# 运行模拟器
simulation_results_2 <- simulate_market(market_scenario, individual_betas)

print("=== 市场份额模拟预测结果 (Market Share Simulation) ===")
print(simulation_results_2)
write.csv(simulation_results_2, "DataProcessing/S4-3.2_simulation_results_2.csv", row.names = FALSE, fileEncoding = "UTF-8")

# # 合并两次模拟预测结果
# combined_simulation_results <- bind_rows(simulation_results_1, simulation_results_2)


# ----------------------------------------------------------------------
# 4. 计算所有组合 WTP
# ----------------------------------------------------------------------
# 实现了联合分析（Conjoint Analysis）中最核心的商业量化指标——支付意愿（WTP, Willingness to Pay）计算。
# 它的核心思想是：将抽象的“心理效用值（Utility）”转化为真金白银的“货币价值（人民币/元）”。

# 4.1. 提取群体平均效用
mean_betas <- colMeans(individual_betas[, -1])
print(mean_betas)


# 4.2. 计算价格货币化系数 (以 Price_1 到 Price_3 为基准)  
# 建立效用与货币的“汇率” (rmb_per_utility)
price_range <- mean_betas["Price_1"] - mean_betas["Price_3"]
price_gap   <- 3000 - 1000  # 价格跨度 2000 元
rmb_per_utility <- price_gap / price_range

# 保存为 Data Frame
conversion_df <- data.frame(
  Price_Range = price_range,
  Price_Gap = price_gap,
  rmb_per_utility = rmb_per_utility
)
write.csv(conversion_df, "DataProcessing/S4-4.2_conversion_df.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 查看保存的结果
print(conversion_df)

# 4.3. 自动计算各项升级的 WTP
# 实现了消费者支付意愿（WTP, Willingness to Pay）的批量量化与自动化表格生成。
# 目标：将产品硬件升级、品牌跨越、价格变动带来的抽象心理效用变化（ΔU），乘以刚刚算出的“效用-金额折算系数（rmb_per_utility）”，最终转化为消费者心理认同的具体人民币金额（元）。
# 自动计算各项升级与品牌/价格跨越的 WTP
wtp_results <- data.frame(
  Feature_Upgrade = c(
    "续航升级 (1 Day -> 7 Days)",
    "品牌跨越 (Brand A -> Brand B)",
    "品牌跨越 (Brand A -> Brand C)",
    "品牌跨越 (Brand B -> Brand C)", # 👈 新增：品牌 B -> C 跨越
    "价格提档 (1000元 -> 2000元)",
    "价格提档 (2000元 -> 3000元)",
    "价格提档 (1000元 -> 3000元)"
  ),
  Utility_Change = c(
    mean_betas["Battery_2"] - mean_betas["Battery_1"],
    mean_betas["Brand_2"]   - mean_betas["Brand_1"],
    mean_betas["Brand_3"]   - mean_betas["Brand_1"],
    mean_betas["Brand_3"]   - mean_betas["Brand_2"], # 👈 Brand 3 - Brand 2
    mean_betas["Price_2"]   - mean_betas["Price_1"],
    mean_betas["Price_3"]   - mean_betas["Price_2"],
    mean_betas["Price_3"]   - mean_betas["Price_1"]
  )
) %>%
  mutate(
    WTP_RMB = round(Utility_Change * rmb_per_utility, 1)
  )

print("=== 消费者支付意愿 (WTP) 全场景结果 ===")
print(wtp_results)

write_xlsx(wtp_results, "DataProcessing/S4-4.3_wtp_results.xlsx")

