library(readxl)
library(tidyverse)

# 1. 读取数据
file_path <- "D:/37_Phd_thesis/0_Chapter1/Section_26/mountain_proportion.xls"
df <- read_excel(file_path)

# ---【自定义颜色】---
# 确保这里涵盖了你数据中剩下的所有分类
my_colors <- c(
  "H" = "#4a4e69",          
  "UM" = "#4DBBD5",  
  "LM" = "#00A087",  
  "L" = "#ffb4a2"
)
# --------------------

# 2. 数据处理：筛选非空值 -> 排序 -> 取Top 20
plot_data <- df %>%
  # (1) 清理空格 (防止 "High income " 这种隐形空格导致颜色不显示)
  mutate(`United Nations` = trimws(`United Nations`)) %>%
  
  # (2) 【新增步骤】过滤掉 United Nations 为空值的行
  filter(!is.na(`United Nations`)) %>%
  
  # (3) 过滤掉数值或名称为空的行 (常规检查)
  filter(!is.na(Country_kNDVI_loss_proportion)) %>%
  filter(!is.na(NAME)) %>%
  
  # (4) 排序并取前20
  arrange(desc(Country_kNDVI_loss_proportion)) %>%
  head(15)

# 3. 绘图
ggplot(plot_data, aes(x = Country_kNDVI_loss_proportion, 
                      y = reorder(FENAME, Country_kNDVI_loss_proportion), 
                      fill = `United Nations`)) +
  geom_col(width = 0.8) +
  
  # 颜色映射
  scale_fill_manual(values = my_colors) +
  
  # 标签和标题
  labs(
    x = "Vegetation Degradation Proportion", 
    y = NULL, 
    fill = "Income Level"
  ) +
  
  # 主题
  theme_bw() +
  theme(
    axis.text.y = element_text(size = 10, color = "black"),
    legend.position = c(0.8, 0.2), 
    legend.background = element_rect(fill = "white", color = "black"),
    panel.grid.major.y = element_blank()
  )