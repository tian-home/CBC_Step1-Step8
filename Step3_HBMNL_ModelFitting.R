# ------------------------------------------------------------------------------
# 0. 加载packages
# ------------------------------------------------------------------------------
# 如果未安装，请先运行: install.packages(c("readr", "dplyr", "gmnl", "ChoiceModelR"))

library(readr)
library(dplyr)
library(gmnl)
library(dfidx)
library(mlogit)
library(ChoiceModelR)
library(tibble)

# ------------------------------------------------------------------------------
# 1. 读取design_long、原始问卷宽表文件
# ------------------------------------------------------------------------------
# 1.1 导入数据(CNC需要的Long表)
raw_data <- read_csv("DataProcessing/S2-2.3_sim_data_5400x8.csv", show_col_types = FALSE)

# 1.2 检查数据维度 (应该是 5400 行)
dim(raw_data)
head(raw_data)
write.csv(raw_data, "DataProcessing/S3-1.1_raw_data_5400x8.csv", row.names = FALSE, fileEncoding = "UTF-8")


# ------------------------------------------------------------------------------
# 2. 经典多项 Logit 模型 (MLE 极大似然估计)
# ------------------------------------------------------------------------------
# gmnl 包需要使用 dfidx 格式的数据索引

# 2.1 将自变量转为 Factor 因子类型（确保有正确的 Baseline）
mle_data <- raw_data %>%
  select(ID, QID, ALT, Brand, Battery, Price, task_id, RES) %>%
  mutate(
    Brand   = factor(Brand, levels = c("BrandA", "BrandB", "BrandC")),
    Battery = factor(Battery, levels = c("1Day", "7Days")),
    Price   = factor(Price, levels = c("1000", "2000", "3000"))
  )
head(mle_data)
write.csv(mle_data, "DataProcessing/S3-2.1_mle_data_5400x8.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 查看 raw_data 的类型（输出是 "character"）
class(raw_data$Brand)
# 查看 mle_data 的类型（输出是 "factor" 以及具体 Level 顺序）
class(mle_data$Brand)
levels(mle_data$Brand)

# 2.2 创建 gmnl 专用索引对象 (指定 ID, 题目 QID, 选项 ALT)
# dfidx() 函数在底层把 task_id、ID 和 ALT 这三列从常规数据列中“抽走”了，
# 合并打包成了一个名为 idx 的特殊列表列（List Column）。
# 在右侧 Environment 窗口中：数据面板（Data）：5 个常规数据变量：QID, Brand, Battery, Price, RES
# 1 个复合索引变量：idx（内部包含了 task_id, ID, ALT 三项结构）总计：5 + 1 = 6 variables
# 数据持久化保存（推荐使用 .rds 替代 .csv）!!!

gmnl_data <- dfidx(
  mle_data,
  idx = list(c("task_id", "ID"), "ALT"),
  choice = "RES"
)
head(gmnl_data)
write.csv(gmnl_data, "DataProcessing/S3-2.2_gmnl_data_5400x6.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 推荐的持久化保存方式（保存为 .rds）
saveRDS(gmnl_data, "DataProcessing/S3-2.2_gmnl_data.rds")

# 后续如果需要重新调用，直接读取：
# gmnl_data <- readRDS("DataProcessing/S3-2.2_gmnl_data.rds")

# 2.3 运行、查看 MLE 估计 (Standard MNL)
# fit_mle <- gmnl(RES ~ Brand + Battery + Price | 0, data = gmnl_data)  报错后改用 mlogit
fit_mle <- mlogit(RES ~ Brand + Battery + Price | 0, data = gmnl_data)
# 查看 MLE 模型拟合结果 (平均偏好系数 Beta)
summary(fit_mle)

# 2.4 保存模型
# 1. 保存 fit_mle 模型到本地
saveRDS(fit_mle, "DataProcessing/S3-2.4_fit_mle_model.rds")
# 2. 今后如需重新调用该模型（无需重新拟合），直接加载：
# fit_mle <- readRDS("DataProcessing/S3-2.4_fit_mle_model.rds")

# 2.5 summary导出
# 1. 提取 summary 中的系数矩阵并转为数据框
mle_summary_df <- as.data.frame(summary(fit_mle)$CoefTable) %>%
  rownames_to_column(var = "Attribute_Level")
# 2. 导出为 CSV 表格
write.csv(mle_summary_df, "DataProcessing/S3-2.5_fit_mle_coefficients.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 2.6 使用 stargazer 包（最推荐，商业 PPT/网页渲染首选）
# stargazer 是离散选择模型（MNL/Logit）导出中最常用的工具，能直接将 fit_mle 模型对象转化为美观的 HTML 网页表格。
# 1. 安装并加载 stargazer 包
if(!require(stargazer)) install.packages("stargazer")
library(stargazer)

# 2. 直接导出为 HTML 文件
stargazer(
  fit_mle, 
  type = "html", 
  out = "DataProcessing/S3-2.6_fit_mle_report.html",
  title = "CBC 极值似然估计 (MLE) 回归模型汇总",
  covariate.labels = c("品牌: BrandB", "品牌: BrandC", "续航: 7Days", "价格: 2000", "价格: 3000"),
  dep.var.labels = "受访者选择 (Choice)",
  single.row = FALSE # 是否将标准误与系数合为一行显示
)



# ------------------------------------------------------------------------------
# 3. 层次贝叶斯多项 Logit 模型 (HB-MNL)
# ------------------------------------------------------------------------------
# ChoiceModelR 要求严格的列顺序：
# [1:ID, 2:Task, 3:Alt, 4:Y (选中的ALT编号 1/2/3), 5:X1, 6:X2, ...]

# 3.1 格式重构：将 0/1 的 RES 转换为具体选中的 ALT 编号
# MLE (gmnl / mlogit)：采用全展现视角。它需要看到每一个选项（包括未选中的选项），利用 0/1 哑变量（RES）来计算每个选项被选中的概率。
# HB-MNL (ChoiceModelR)：采用任务响应视角。它的底层 MCMC 算法要求把每一道选择题作为单独的一行处理，直接告知模型“受访者在这道题选了第几个选项（1/2/3）”。

hb_data_prep <- raw_data %>%
  filter(RES == 1) %>%
  select(ID, QID, Choice = ALT)
write.csv(hb_data_prep, "DataProcessing/S3-3.1_hb_data_prep_1800x3.csv", row.names = FALSE, fileEncoding = "UTF-8")


# 3.2 提取每个 Task 的设计矩阵 (每个 task 包含 3 个选项的属性)
# 核心任务是构建 HB-MNL（层次贝叶斯）算法所需的“实验设计矩阵（Design Matrix）”，
# 并将文本型的属性变量转化为 ChoiceModelR 强制要求的 基于 1 开始的整数类别编码（Integer Categorical Coding）
# 作用：将原来的字符串属性映射为从1开始递增的整数（如1,2,3）。
# 映射关系详解：Brand：BrandA→1,BrandB→2,BrandC→3Battery：1Day→1,7Days→2Price：1000→1,2000→2,3000→3

hb_design <- raw_data %>%
  select(ID, QID, ALT, Brand, Battery, Price) %>%
  mutate(
    Brand   = as.numeric(factor(Brand, levels = c("BrandA", "BrandB", "BrandC"))),
    Battery = as.numeric(factor(Battery, levels = c("1Day", "7Days"))),
    Price   = as.numeric(factor(Price, levels = c("1000", "2000", "3000")))
  )
head(hb_design)
write.csv(hb_design, "DataProcessing/S3-3.2_hb_design_5400x6.csv", row.names = FALSE, fileEncoding = "UTF-8")


# 3.3 合并成 ChoiceModelR 的标准输入矩阵 (5400 行)
# 核心任务是将实验设计矩阵（hb_design）与受访者实际选择数据（hb_data_prep）进行最终合并，
# 并转换为 ChoiceModelR 包强制要求的数据类型（纯数值矩阵 Matrix）。
# cmr 是 R 语言包 ChoiceModelR 的首字母缩写，专门为 ChoiceModelR 算法包准备的输入矩阵（ChoiceModelR Input Matrix）

cmr_input <- hb_design %>%
  left_join(hb_data_prep, by = c("ID", "QID")) %>%
  select(ID, QID, ALT, Brand, Battery, Price, Choice) %>%
  as.matrix()   # data.frame 或 tibble 对象，转化为底层纯数值矩阵（Numeric Matrix）。
write.csv(cmr_input, "DataProcessing/S3-3.3_cmr_input_5400x7.csv", row.names = FALSE, fileEncoding = "UTF-8")


# 把 Choice 转为标准的 0/1 匹配（只有当 ALT 等于选择项时为 1，其余为 0）
# 核心目的，是将因变量（Choice）从“任务级选项编号”（如 1、2、3）转换为“行级 0/1 二元决策标识（Binary Choice Indicator）”

cmr_input <- hb_design %>%
  left_join(hb_data_prep, by = c("ID", "QID")) %>%
  mutate(Choice = ifelse(ALT == Choice, 1, 0)) %>%
  select(ID, QID, ALT, Brand, Battery, Price, Choice) %>%
  as.matrix()
write.csv(cmr_input, "DataProcessing/S3-3.3_cmr_input(res01)_5400x7.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 验证前 6 行数据结构
head(cmr_input)



# ------------------------------------------------------------------------------
# 4. HB-MNL（层次贝叶斯多项 Logit 模型）核心估计算法
# ------------------------------------------------------------------------------


# 1. 定义每个属性的 Level 数量 (Brand: 3, Battery: 2, Price: 3)
attribute_levels <- c(3, 2, 3)

# 2. 属性编码类型 (0 代表离散分类变量)
# attribute_types / xcoding：定义各属性的编码模式。
# 0：表示该属性为离散分类变量（Categorical Variable）。ChoiceModelR 会在内部自动对其进行哑变量/效应编码处理。
# 1：（若填 1）表示该属性为连续线性变量（Continuous Variable），例如直接将价格当作连续数值估计。此处全部设为 0 确保进行非线性离散估计。
# 这 3 个属性全都要按“离散分类变量”（Categorical Variable）来估计个体效用（Part-worth Utility），而不是按“连续线性变量”来估计。

# Brand（品牌，3 个 Level）→ 必须是 0品牌（BrandA, BrandB, BrandC）是纯粹的文本类别，根本没有数值大小关系，因此只能用 0 进行离散估计，分别计算出受访者对这三个品牌的独立偏好得分。
# Battery（续航，2 个 Level）→ 设为 0只有 1Day 和 7Days 两个离散选项，作为分类变量（0）处理最符合离散选择实验的实际设定。
# Price（价格，3 个 Level）→ 选择 0 的商业考量（核心区别）价格虽然是数字（1000, 2000, 3000），但设为 0 可以捕捉非线性（Non-linear）的心理偏好与门槛效应：如果设为 0（离散）：模型会分别计算出受访者对 1000 元、2000 元、3000 元的独立效用。你能观察到“从 1000 到 2000”与“从 2000 到 3000”的偏好下降幅度是否相同（例如是否存在心理关口）。如果设为 1（线性）：模型会强制认为“价格每增加 1000 元，效用就固定下降同样的 $x$ 点”。这种假设往往过于僵硬，容易掩盖真实的心理价格门槛。
attribute_types <- c(0, 0, 0)

# 3. 构造 100 行 1 列的 demos 占位矩阵
# 逻辑：HB 模型分为两层结构：Lower-Level（个体层）：估计每个受访者独立的效用系数（$\beta_i$）。Upper-Level（总体/协变量层）：利用受访者的背景特征（如年龄、收入）解释个体效用均值的差异。
# 后续进一步分析代码待添加!!!
n_units <- length(unique(cmr_input[, 1]))
demos_matrix <- matrix(1, nrow = n_units, ncol = 1)

# 4. 设定 MCMC 参数（注意在 mcmc 列表中加入 padd 参数说明属性 Level 结构）
# 这段代码用于定义 MCMC（马尔可夫链蒙特卡洛）算法的控制参数列表，直接决定了 HB-MNL 模型估算过程中的迭代次数、数据保存频率以及属性维度的解析方式。
mcmc_settings <- list(
  R = 10000,         # 在正式的商业分析与学术研究项目中，普遍20,000～50,000，极端复杂模型甚至会设为 100,000
  keep = 5,        # 抽样保留间隔  合理值：R/2000
  bayesdraw = 1,     # 保留个人级别的 Beta 抽样结果
  padd = attribute_levels  # 传入各属性 level 数向量 c(3, 2, 3)
)

# 5. 执行 HB-MNL 模型拟合（显式传入 directory 参数）
# 这段代码是执行 HB-MNL（层次贝叶斯多项 Logit）模型估计的底层核心命令。它调用 ChoiceModelR 包的底层 C++ 引擎，正式开启 MCMC（马尔可夫链蒙特卡洛）迭代抽样，并将最终估计结果赋给 fit_hb 变量。
# HB-MNL 是 Hierarchical Bayesian Multinomial Logit 的缩写。即，层次贝叶斯多项 Logit 模型。
# Logit（Logistic Unit 的缩写）在统计学与离散选择分析中，本质是一种将不可直接观测的“偏好效用值”（Utility）转化为可观察的“选择概率”（Probability）的数学映射函数。在联合分析（Conjoint Analysis）与 HB-MNL 模型中，Logit 扮演了“效用转化为选择决策”的桥梁角色。

# 自动生成文件
# Rbetas.csv（最核心文件）：记录所有受访者在保留抽样点上的个体效用（Beta）抽样值。后期的 Burn-in 过滤与个体效用提取（ind_betas）全部基于此文件。
# Rout.txt / RLOG.txt：记录 MCMC 运行过程中的对数似然值（Log-Likelihood）、总体均值（Upper-level Means）与方差协方差矩阵的收敛轨迹，用于检查 MCMC 链是否收敛。
# Rdem.csv：记录人口学协变量（Demos）对个体效用影响的系数估计值（若使用占位矩阵，则记录截距项）。

fit_hb <- ChoiceModelR::choicemodelr(
  data = cmr_input,
  xcoding = attribute_types, #指定属性的编码与估计方式。传入值 c(0, 0, 0)：告知算法将全部 3 个属性当作离散分类变量处理，为每个 Level 独立估计 Part-worth 效用值，用以捕捉非线性与心理关口效应。
  mcmc = mcmc_settings,
  demos = demos_matrix, # 作用：传入受访者人口统计学特征矩阵（Upper-Level 协变量）
  directory = getwd()  # 指定输出目录为当前工作目录
)
####


# 6. 读取结果
# 1. 读取个体效用 CSV 文件
# Betas（希腊字母B的复数形式）的误写。在联合分析（Conjoint Analysis）与离散选择模型（HB-MNL）的语境下，Betas 指的就是“Beta 系数”，即“部分效用值（Part-worth Utilities）”。
individual_betas <- read.csv("Rbetas.csv", header = TRUE)
# 3. 查看前 6 位受访者的个体效用值
head(individual_betas)
# 计算各属性 Level 的群体平均效用
colMeans(individual_betas[, -1])

# 7. 保存模型
# 保存模型估计对象
saveRDS(fit_hb, "Models/step3_hb_mnl_model.rds")

# 后续调用
# fit_hb <- readRDS("Models/step3_hb_mnl_model.rds")