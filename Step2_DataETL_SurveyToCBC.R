library(readr)
library(dplyr)
library(tidyr)

# ------------------------------------------------------------------------------
# 1. 读取design_long、原始问卷宽表文件
# ------------------------------------------------------------------------------
design_long <- read_csv(
  "DataProcessing/S1-3.1_design_long_54x5.csv",
  show_col_types = FALSE
)


raw_survey_wide <- read_csv(
  "DataProcessing/S1-4.4_raw_survey_wide_100x21.csv",
  show_col_types = FALSE
)

# 人口学变量 (Face1, Face2) 提取为独立透视表 (用于后续交叉分析)
demographics_df <- raw_survey_wide %>%
  select(ID, Face1_Gender, Face2_Age)

# 查看维度 (应为 100 行 x 21 列)
dim(raw_survey_wide)

# 预览前几行数据
head(raw_survey_wide)

# 检查列名与数据类型类型
glimpse(raw_survey_wide)


# ------------------------------------------------------------------------------
# 2. 商业数据清洗与格式转换 (Wide -> Long CBC Model Format)
# ------------------------------------------------------------------------------

# 1. 确保试验设计卡片表 (design_long) 已载入
# 如果内存中没有 design_long，可以从之前的 csv 载入：

# 2. 将原始宽表 (raw_survey_wide) 透视展开为用户选择长表 (1800 行)
user_choices_long <- raw_survey_wide %>%
  select(ID, starts_with("Q")) %>%
  pivot_longer(
    cols = starts_with("Q"),
    names_to = "Q_Name",
    values_to = "Chosen_ALT"
  ) %>%
  mutate(
    # 提取数字题号，转为 integer，确保与设计表的 QID 类型统一
    QID = as.integer(gsub("Q", "", Q_Name)),
    Chosen_ALT = as.integer(Chosen_ALT),
    ID = as.integer(ID)
  ) %>%
  select(ID, QID, Chosen_ALT)

write.csv(user_choices_long, "DataProcessing/S2-2.2_user_choices_long_1800x3.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 3. 与实验设计卡片矩阵合并，重构生成 CBC 可用的 5,400 行长表 (sim_data)
sim_data <- expand_grid(
  ID = unique(raw_survey_wide$ID),
  QID = unique(design_long$QID)
) %>%
  # 匹配 54 行试验设计的属性卡片
  left_join(design_long, by = "QID", relationship = "many-to-many") %>%
  # 匹配用户在每道题里的实际选择
  left_join(user_choices_long, by = c("ID", "QID")) %>%
  # 👈 关键点：加上 mutate( 来创建新列
  mutate(
    # 核心转换逻辑：判断当前属性卡片的 ALT 是否就是用户勾选的 Chosen_ALT
    RES = ifelse(ALT == Chosen_ALT, 1L, 0L),
    task_id = paste(ID, QID, sep = "_")
  ) %>%
  # 按标准 CBC 长表结构排列列顺序并排序
  select(QID, ALT, Brand, Battery, Price, ID, task_id, RES) %>%
  arrange(ID, QID, ALT)

head(sim_data, 9)

write.csv(sim_data, "DataProcessing/S2-2.3_sim_data_5400x8.csv", row.names = FALSE, fileEncoding = "UTF-8")


# 4. 数据转化校验
cat("--- 格式转换校验结果 ---\n")
cat("总行数 (应为 5400):", nrow(sim_data), "\n")
cat("实际选择总数 (RES=1 数量，应为 1800):", sum(sim_data$RES), "\n")
cat("缺失值数量 (应为 0):", sum(is.na(sim_data)), "\n")
