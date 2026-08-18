# 0. 加载必要的 R 包
library(support.CEs)
library(dplyr)
library(tidyr)


# 设置随机种子以保证结果可复现
set.seed(123)


# ------------------------------------------------------------------------------
# 1. 定义属性与其水平 (Attribute & Level Definition)
# ------------------------------------------------------------------------------
attrs <- list(
  Brand   = c("BrandA", "BrandB", "BrandC"), # 3 levels
  Battery = c("1Day", "7Days"),               # 2 levels
  Price   = c("1000", "2000", "3000")        # 3 levels
)

# ------------------------------------------------------------------------------
# 2. 生成正交选择集设计 (Experimental Design - 三选一)
# ------------------------------------------------------------------------------
cbc_design <- rotation.design(
  attribute.names = attrs,
  nalternatives   = 3,
  nblocks         = 1,
  seed            = 123
)


# ------------------------------------------------------------------------------
# 3. 提取设计矩阵并模拟 100 位受访者的选择数据
# ------------------------------------------------------------------------------
design_matrix <- as.data.frame(cbc_design$alternatives)
write.csv(design_matrix, "DataProcessing/S1-3.0_design_matrix_18x18.csv", row.names = FALSE, fileEncoding = "UTF-8")
typeof(design_matrix)

# 3.1 直接将 cbc_design 组合成干净的 54 行标准设计长表 (18题 × 3选项)
design_long <- bind_rows(cbc_design$alternatives) %>%
  select(QID = QES, ALT, Brand, Battery, Price) %>%
  arrange(QID, ALT)

write.csv(design_long, "DataProcessing/S1-3.1_design_long_54x5.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 3.2 扩展到 100 位受访者 (直接生成 5400 行长表)
n_respondents <- 100

sim_data <- design_long %>%
  # 给每个人复制一份完整的 54 行设计表
  slice(rep(1:n(), times = n_respondents)) %>%
  mutate(
    ID = rep(1:n_respondents, each = nrow(design_long)),
    task_id = paste(ID, QID, sep = "_")
  )
write.csv(sim_data, "DataProcessing/S1-3.2_sim_data_5400x7.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 3.3 模拟效用与选择
sim_data <- sim_data %>%
  mutate(
    V = 0 +
      0.5 * (Brand == "BrandB") + 0.2 * (Brand == "BrandC") +
      1.2 * (Battery == "7Days") -
      0.6 * (Price == "2000") - 1.2 * (Price == "3000"),
    epsilon = -log(-log(runif(n()))),
    U = V + epsilon
  ) %>%
  group_by(task_id) %>%
  mutate(RES = ifelse(U == max(U), 1, 0)) %>%
  ungroup()

write.csv(sim_data, "DataProcessing/S1-3.3_sim_data_5400x11.csv", row.names = FALSE, fileEncoding = "UTF-8")

  # ------------------------------------------------------------------------------
# 4. 从 sim_data 逆向还原问卷系统原始导出数据 (Wide Format)
# ------------------------------------------------------------------------------

# 4.1 删除模拟数据中 V,epsilon,U三列作为调研原始数据
sim_data <- sim_data[, !names(sim_data) %in% c("V", "epsilon", "U")]

write.csv(sim_data, "DataProcessing/S1-4.1_sim_data_5400x8.csv", row.names = FALSE, fileEncoding = "UTF-8")


# 4.2 提取受访者在每道题中真正选择的选项 (RES == 1)
user_choices <- sim_data %>%
  filter(RES == 1) %>%
  select(ID, QID, ALT) %>%
  mutate(Q_Name = paste0("Q", QID)) # 生成标准题号列名 Q1, Q2, ..., Q18

write.csv(user_choices, "DataProcessing/S1-4.2_user_choices_1800x4.csv", row.names = FALSE, fileEncoding = "UTF-8")


# 4.3 将长表展平为宽表 (把 Q1-Q18 变成 18 个独立的列)
raw_survey_wide <- user_choices %>%
  pivot_wider(
    id_cols = ID,
    names_from = Q_Name,
    values_from = ALT
  )

write.csv(raw_survey_wide, "DataProcessing/S1-4.3_raw_survey_wide_100x19.csv", row.names = FALSE, fileEncoding = "UTF-8")


# 4.4 模拟注入问卷平台的配额/人口学变量 (如性别 Face1_Gender, 年龄 Face2_Age)
set.seed(123)
raw_survey_wide <- raw_survey_wide %>%
  mutate(
    Face1_Gender = sample(c("Male", "Female"), n(), replace = TRUE),
    # 年龄：4 个选项
    Face2_Age    = sample(c("18-25", "26-35", "36-45", "46+"), n(), replace = TRUE),
    # 收入：3 个选项 (低收入 Low, 中收入 Mid, 高收入 High)
    Face3_Income = sample(c("Low", "Mid", "High"), n(), replace = TRUE),
    .after = ID # 放在 ID 列后面
  )

# 导出为最终的“问卷平台原始 CSV”
write.csv(raw_survey_wide, "DataProcessing/S1-4.4_raw_survey_wide_100x21.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 查看前 6 行预览
head(raw_survey_wide)
