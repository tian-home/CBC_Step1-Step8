# ==============================================================================
# Step 7: 细分人群偏好偏离度热力图 (Delta Heatmap Analysis)
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. 加载必要的 R 包与创建导出目录
# ------------------------------------------------------------------------------
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(writexl)

if (!dir.exists("DataProcessing")) {
  dir.create("DataProcessing")
}

# ------------------------------------------------------------------------------
# 1. 导入 Step 5 数据并计算大盘均值与人群 Delta 矩阵
# ------------------------------------------------------------------------------
# 1.1 读取 Step 5 的属性重要性数据框
importance_df <- read_csv("DataProcessing/S5-1.4_importance_df_100x17.csv", show_col_types = FALSE)

# 1.2 计算全人群 (大盘) 属性重要性均值
overall_imp <- importance_df %>%
  summarise(
    Mean_Imp_Battery = mean(Imp_Battery),
    Mean_Imp_Price   = mean(Imp_Price),
    Mean_Imp_Brand   = mean(Imp_Brand)
  )

# 1.3 计算各细分人群 (Segment) 的属性重要性均值
segment_imp <- importance_df %>%
  group_by(Segment) %>%
  summarise(
    Seg_Imp_Battery = mean(Imp_Battery),
    Seg_Imp_Price   = mean(Imp_Price),
    Seg_Imp_Brand   = mean(Imp_Brand),
    .groups = "drop"
  )

# 1.4 计算 Delta 矩阵 (Delta = 人群均值 - 大盘均值)
delta_df <- segment_imp %>%
  mutate(
    Delta_Battery = round(Seg_Imp_Battery - overall_imp$Mean_Imp_Battery, 1),
    Delta_Price   = round(Seg_Imp_Price   - overall_imp$Mean_Imp_Price,   1),
    Delta_Brand   = round(Seg_Imp_Brand   - overall_imp$Mean_Imp_Brand,   1)
  )

print("=== 各人群偏好相对于大盘的 Delta 矩阵 (%) ===")
print(delta_df %>% select(Segment, starts_with("Delta_")))

# 导出 Delta 矩阵表格
write.csv(delta_df, "DataProcessing/S7-1.4_delta_matrix_3x7.csv", row.names = FALSE, fileEncoding = "UTF-8")

# ------------------------------------------------------------------------------
# 2. 长图表透视 (Pivot Long) 与文本标签格式化
# ------------------------------------------------------------------------------
delta_long <- delta_df %>%
  select(Segment, starts_with("Delta_")) %>%
  pivot_longer(
    cols = starts_with("Delta_"), 
    names_to = "Attribute", 
    values_to = "Delta"
  ) %>%
  mutate(
    Attribute = case_when(
      Attribute == "Delta_Battery" ~ "续航 (Battery)",
      Attribute == "Delta_Price"   ~ "价格 (Price)",
      Attribute == "Delta_Brand"   ~ "品牌 (Brand)"
    ),
    # 格式化数据标签：正数自动带 + 号 (如 +12.5%)，负数直接显示 (如 -8.3%)
    Label = ifelse(Delta > 0, paste0("+", Delta, "%"), paste0(Delta, "%"))
  )

# ------------------------------------------------------------------------------
# 3. 绘制 Delta 热力图 (Grid Heatmap)
# ------------------------------------------------------------------------------
# 热力图通过颜色冷暖和百分比数字，展示了各个细分人群相对于市场大盘的偏好倾斜方向：
p_delta_heatmap <- ggplot(delta_long, aes(x = Attribute, y = Segment, fill = Delta)) +
  geom_tile(color = "white", linewidth = 1.2) + # 绘制色块格与白边网格
  geom_text(aes(label = Label), color = "black", fontface = "bold", size = 4.5) +
  # 设置双极分化渐变调色板 (红/黄/蓝冷暖对比)
  scale_fill_gradient2(
    low = "#4575b4",      # 显著低于大盘 (蓝色)
    mid = "#ffffbf",      # 接近大盘水平 (浅黄)
    high = "#d73027",     # 显著高于大盘 (红色)
    midpoint = 0,
    name = "相对大盘\n偏离度 (%)"
  ) +
  labs(
    title = "消费者细分人群偏好偏离度热力图 (Delta Heatmap)",
    subtitle = "数值 (Δ) = 该人群属性重要性均值 - 全人群平均水平 (大盘)",
    x = "决策驱动属性",
    y = "细分人群 (Segment)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14, margin = margin(b = 6)),
    plot.subtitle = element_text(size = 10, color = "gray30", margin = margin(b = 12)),
    axis.text = element_text(size = 11, face = "bold", color = "black"),
    axis.title = element_text(size = 11, face = "bold"),
    legend.title = element_text(size = 9, face = "bold"),
    panel.grid = element_blank()
  )

print(p_delta_heatmap)

# 导出高质量图表
ggsave("DataProcessing/S7-3_delta_heatmap.png", p_delta_heatmap, width = 7.5, height = 5, dpi = 300)

# ------------------------------------------------------------------------------
# 4. 导出 Excel 分析报告
# ------------------------------------------------------------------------------
writexl::write_xlsx(
  list(
    "Delta_Matrix" = delta_df,
    "Delta_Long"   = delta_long
  ),
  path = "DataProcessing/S7-4_delta_heatmap_report.xlsx"
)

cat("\nStep 7 Delta 热力图分析执行完成！结果已存至 DataProcessing 目录。\n")