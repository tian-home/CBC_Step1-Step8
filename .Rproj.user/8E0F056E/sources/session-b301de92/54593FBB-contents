# ==============================================================================
# Step 6: 人口学与细分人群交叉分析 (Demographic & Cross-Tabulation Analysis)
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. 加载必要的 R 包与创建导出目录
# ------------------------------------------------------------------------------
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(writexl)

# ------------------------------------------------------------------------------
# 1. 导入数据与类型标准化合并
# ------------------------------------------------------------------------------
# 1.1 读取 Step 5 导出的偏好与聚类数据
importance_df <- read_csv("DataProcessing/S5-1.4_importance_df_100x17.csv", show_col_types = FALSE)

# 1.2 读取 Step 1 导出的问卷原始人口学数据
raw_survey_wide <- read_csv("DataProcessing/S1-4.4_raw_survey_wide_100x21.csv", show_col_types = FALSE)

# 1.3 统一 ID 类型并提取人口学变量 (Face1_Gender, Face2_Age, Face3_Income)
demographics_df <- raw_survey_wide %>%
  mutate(ID = as.integer(ID)) %>%
  select(ID, Face1_Gender, Face2_Age, Face3_Income)

importance_df <- importance_df %>%
  mutate(
    ID = as.integer(ID),
    Segment = factor(Segment) # 确保 Segment 为因子类型
  )

# 1.4 合并人群聚类与人口学变量
demo_segment_df <- importance_df %>%
  left_join(demographics_df, by = "ID")

# 导出合并后的主数据表
write.csv(demo_segment_df, "DataProcessing/S6-1.4_demo_segment_merged_100x20.csv", row.names = FALSE, fileEncoding = "UTF-8")

head(demo_segment_df)

# ------------------------------------------------------------------------------
# 2. 人口学变量交叉频数表与卡方检验 (Cross-Tabulation & Chi-Square Tests)
# ------------------------------------------------------------------------------

# 2.1 性别 (Gender) vs 人群细分 (Segment)
gender_tab <- table(demo_segment_df$Segment, demo_segment_df$Face1_Gender)
gender_chi <- chisq.test(gender_tab, simulate.p.value = TRUE) # 开启模拟防止小样本报错

gender_summary <- demo_segment_df %>%
  group_by(Segment, Face1_Gender) %>%
  summarise(Count = n(), .groups = "drop") %>%
  group_by(Segment) %>%
  mutate(Percentage = round(Count / sum(Count) * 100, 1))

# 2.2 年龄 (Age) vs 人群细分 (Segment)
age_tab <- table(demo_segment_df$Segment, demo_segment_df$Face2_Age)
age_chi <- chisq.test(age_tab, simulate.p.value = TRUE)

age_summary <- demo_segment_df %>%
  group_by(Segment, Face2_Age) %>%
  summarise(Count = n(), .groups = "drop") %>%
  group_by(Segment) %>%
  mutate(Percentage = round(Count / sum(Count) * 100, 1))

# 2.3 收入 (Income) vs 人群细分 (Segment)
income_tab <- table(demo_segment_df$Segment, demo_segment_df$Face3_Income)
income_chi <- chisq.test(income_tab, simulate.p.value = TRUE)

income_summary <- demo_segment_df %>%
  group_by(Segment, Face3_Income) %>%
  summarise(Count = n(), .groups = "drop") %>%
  group_by(Segment) %>%
  mutate(Percentage = round(Count / sum(Count) * 100, 1))

# 2.4 汇总卡方检验 p 值结果
chi_results <- data.frame(
  Demographic_Variable = c("Gender (Face1)", "Age (Face2)", "Income (Face3)"),
  Chi2_Statistic       = round(c(gender_chi$statistic, age_chi$statistic, income_chi$statistic), 3),
  p_value              = round(c(gender_chi$p.value, age_chi$p.value, income_chi$p.value), 4),
  Significant          = c(gender_chi$p.value < 0.05, age_chi$p.value < 0.05, income_chi$p.value < 0.05)
)

print("=== 人口学交叉检验 (Chi-Square Test Results) ===")
print(chi_results)

write.csv(chi_results, "DataProcessing/S6-2.4_chi_square_results.csv", row.names = FALSE, fileEncoding = "UTF-8")

# ------------------------------------------------------------------------------
# 3. 绘制人口学画像百分比堆叠柱状图
# ------------------------------------------------------------------------------

# 3.1 性别分布图
p_gender <- ggplot(gender_summary, aes(x = Segment, y = Percentage, fill = Face1_Gender)) +
  geom_bar(stat = "identity", position = "fill", width = 0.5) +
  geom_text(aes(label = paste0(Percentage, "%")), 
            position = position_fill(vjust = 0.5), color = "white", fontface = "bold") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("Male" = "#2b5c8f", "Female" = "#d95f02")) +
  labs(
    title = "各细分人群的性别结构 (Gender Distribution by Segment)",
    x = "细分人群 (Segment)", y = "比例", fill = "性别"
  ) +
  theme_bw()

print(p_gender)
ggsave("DataProcessing/S6-3.1_gender_distribution.png", p_gender, width = 7, height = 5)

# 3.2 收入分布图
p_income <- ggplot(income_summary, aes(x = Segment, y = Percentage, fill = Face3_Income)) +
  geom_bar(stat = "identity", position = "fill", width = 0.5) +
  geom_text(aes(label = paste0(Percentage, "%")), 
            position = position_fill(vjust = 0.5), color = "white", fontface = "bold") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "各细分人群的收入结构 (Income Distribution by Segment)",
    x = "细分人群 (Segment)", y = "比例", fill = "收入水平"
  ) +
  theme_bw()

print(p_income)
ggsave("DataProcessing/S6-3.2_income_distribution.png", p_income, width = 7, height = 5)


# 3.3 年龄分布图
p_age <- ggplot(age_summary, aes(x = Segment, y = Percentage, fill = Face2_Age)) +
  geom_bar(stat = "identity", position = "fill", width = 0.5) +
  geom_text(aes(label = paste0(Percentage, "%")), 
            position = position_fill(vjust = 0.5), color = "white", fontface = "bold") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_brewer(palette = "Set3") + # 年龄段为多分类变量，推荐使用 Brewer 渐变调色板
  labs(
    title = "各细分人群的年龄结构 (Age Distribution by Segment)",
    x = "细分人群 (Segment)", y = "比例", fill = "年龄段"
  ) +
  theme_bw()

print(p_age)
ggsave("DataProcessing/S6-3.2_age_distribution.png", p_age, width = 7, height = 5)

# ------------------------------------------------------------------------------
# 4. 人口学变量与偏好属性重要性的方差分析 (ANOVA)
# ------------------------------------------------------------------------------
# 检验不同收入水平（Income）在“价格重要性（Imp_Price）”上是否存在显著差异

anova_income_price <- aov(Imp_Price ~ Face3_Income, data = demo_segment_df)
anova_summary <- summary(anova_income_price)

print("=== 收入与价格重要性方差分析 (ANOVA: Imp_Price by Income) ===")
print(anova_summary)

# ------------------------------------------------------------------------------
# 5. 导出 Excel 多表汇总报告
# ------------------------------------------------------------------------------
writexl::write_xlsx(
  list(
    "Chi2_Results"   = chi_results,
    "Gender_Profile" = gender_summary,
    "Age_Profile"    = age_summary,
    "Income_Profile" = income_summary
  ),
  path = "DataProcessing/S6-5_demographic_analysis_report.xlsx"
)

cat("\nStep 6 人口学交叉分析执行完成！所有结果已成功保存至 DataProcessing 目录。\n")




