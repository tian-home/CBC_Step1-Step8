# ==============================================================================
# Script: Step8_Demographic_HB_Delta.R (两阶段 HB 调节效应热力图 - 稳定版)
# ==============================================================================

library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(writexl)

if (!dir.exists("DataProcessing")) dir.create("DataProcessing")

# ------------------------------------------------------------------------------
# 1. 导入个体效用矩阵 (Beta) 与问卷人口学数据
# ------------------------------------------------------------------------------
# 1.1 读取 Step 3/5 生成的 100 人个体效用值 (Rbetas)
# 业务含义：这组数据代表了消费者最底层的“偏好基因”，比如受访者 1号 对 14天续航的效用是多少、对 3000元价格的负效用是多少。
individual_betas <- read_csv("DataProcessing/S5-1.3_individual_betas_100x9.csv", show_col_types = FALSE)

# 确保列名规范 (ID + 8 个属性效用)

if ("Segment" %in% colnames(individual_betas)) {
  individual_betas <- individual_betas %>% select(-Segment)
}

colnames(individual_betas) <- c(
  "ID",
  "Brand_A", "Brand_B", "Brand_C",
  "Battery_1D", "Battery_7D",
  "Price_1000", "Price_2000", "Price_3000"
)

# 1.2 读取人口学数据并构造哑变量 (对照组: Female, 18-25岁, Low低收入)
raw_survey_wide <- read_csv("DataProcessing/S1-4.4_raw_survey_wide_100x21.csv", show_col_types = FALSE)

demos_df <- raw_survey_wide %>%
  transmute(
    ID          = as.integer(ID),
    Gender_Male = ifelse(Face1_Gender == "Male", 1, 0),
    Age_26_35   = ifelse(Face2_Age == "26-35", 1, 0),
    Age_36_45   = ifelse(Face2_Age == "36-45", 1, 0),
    Age_46_Plus = ifelse(Face2_Age == "46+",   1, 0),
    Income_Mid  = ifelse(Face3_Income == "Mid",  1, 0),
    Income_High = ifelse(Face3_Income == "High", 1, 0)
  )
write.csv(demos_df, "DataProcessing/S8-1.2_demos_df_100x7.csv", row.names = FALSE, fileEncoding = "UTF-8")


# 1.3 按 ID 关联人口特征与个体 Beta 效用
merged_df <- individual_betas %>%
  left_join(demos_df, by = "ID")
write.csv(merged_df, "DataProcessing/S8-1.3_merged_df_100x15.csv", row.names = FALSE, fileEncoding = "UTF-8")


# ------------------------------------------------------------------------------
# 2. 计算人口特征调节效应矩阵 (Delta Matrix)
# ------------------------------------------------------------------------------
# 提取属性效用矩阵 (Y) 与 人口哑变量矩阵 (X)
beta_cols <- c("Brand_A", "Brand_B", "Brand_C", "Battery_1D", "Battery_7D", "Price_1000", "Price_2000", "Price_3000")
demo_cols <- c("Gender_Male", "Age_26_35", "Age_36_45", "Age_46_Plus", "Income_Mid", "Income_High")

Y_betas <- as.matrix(merged_df[, beta_cols])
X_demos <- as.matrix(merged_df[, demo_cols])

# 多元线性回归模型：Y = X * Delta + E
fit_mv <- lm(Y_betas ~ X_demos)

# 提取 Delta 系数矩阵 (剔除 Intercept 截距项，保留 6 行 x 8 列)
delta_matrix <- coef(fit_mv)[-1, ]
rownames(delta_matrix) <- demo_cols

print("=== 人口属性调节效应矩阵 (Delta Matrix) ===")
print(round(delta_matrix, 3))

write.csv(delta_matrix, "DataProcessing/S8-2_delta_matrix_6x8.csv", fileEncoding = "UTF-8")

# ------------------------------------------------------------------------------
# 3. 可视化：绘制 Delta 调节效应热力图
# ------------------------------------------------------------------------------
delta_long <- as.data.frame(delta_matrix) %>%
  tibble::rownames_to_column(var = "Demographic") %>%
  pivot_longer(-Demographic, names_to = "Attribute_Level", values_to = "Delta_Value") %>%
  mutate(
    Attribute_Level = factor(Attribute_Level, levels = beta_cols),
    Demographic     = factor(Demographic, levels = rev(demo_cols))
  )

p_delta_heatmap <- ggplot(delta_long, aes(x = Attribute_Level, y = Demographic, fill = Delta_Value)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = sprintf("%.2f", Delta_Value)), color = "black", fontface = "bold", size = 3.8) +
  scale_fill_gradient2(
    low = "#313695", mid = "#ffffbf", high = "#a50026", 
    midpoint = 0, name = "Delta 效应值"
  ) +
  labs(
    title = "人口特征对产品属性效用的调节效应 (Delta 热力图)",
    subtitle = "基准对照组: 性别(Female) | 年龄(18-25岁) | 收入(Low低收入)",
    x = "产品属性水平 (Attribute Levels)",
    y = "人口特征哑变量 (Demographics)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, face = "bold", color = "black"),
    axis.text.y = element_text(face = "bold", color = "black"),
    plot.title = element_text(face = "bold", size = 14, margin = margin(b = 5)),
    plot.subtitle = element_text(size = 10, color = "gray30", margin = margin(b = 12)),
    panel.grid = element_blank()
  )

print(p_delta_heatmap)
ggsave("DataProcessing/S8-3_delta_heatmap.png", p_delta_heatmap, width = 8.5, height = 5.5, dpi = 300)

# ------------------------------------------------------------------------------
# 4. 导出 Excel 多表分析报告
# ------------------------------------------------------------------------------
writexl::write_xlsx(
  list(
    "Delta_Matrix" = as.data.frame(delta_matrix) %>% rownames_to_column(var = "Demographic"),
    "Delta_Long"   = delta_long
  ),
  path = "DataProcessing/S8-4_demographic_delta_report.xlsx"
)

cat("\nStep 8 全流程成功运行完毕！热力图与报告已保存至 DataProcessing 目录。\n")