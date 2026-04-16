library(ggplot2)
library(readxl)
library(tidyverse)
library(ggside)
library(gghalves)
library(agricolae)
library(eoffice)

# 读取 Excel 数据（取前4列）
file_path <- "D:/37_Phd_thesis/0_Chapter3/4.3.3_inequlity/bupingdeng.xlsx"  # 替换为你的文件路径
df <- read_excel(file_path, sheet = "Amphibian") %>% select(1:4)

# 转换成长格式
df_long <- df %>% pivot_longer(cols = everything(), names_to = "Category", values_to = "Value")

# 按 Excel 中列顺序排列 Category
df_long$Category <- factor(df_long$Category, levels = colnames(df))

# 颜色设置
my_colors <- c("#E63946", "#fb8500", "#A8DADC", "#457B9D", "#1D3557", "#ffb703",
               "#dda15e", "#bc6c25", "#ffcad4")
my_colors <- rep(my_colors, length.out = length(levels(df_long$Category)))

# 绘图
p <- ggplot(df_long, aes(x = Category, y = Value, fill = Category, color = Category)) +
  # 小提琴图偏左，裁剪 KDE 范围
  geom_half_violin(aes(x = as.numeric(Category) - 0.2),
                   trim = TRUE,  # 裁剪KDE仅限实际数据范围
                   alpha = 0.7, width = 0.9, color = "black") +
  # 箱线图偏左
  geom_boxplot(aes(x = as.numeric(Category) - 0.2),
               width = 0.12, outlier.shape = NA, alpha = 0.9, color = "black") +
  # 散点图偏右
  geom_jitter(aes(x = as.numeric(Category) + 0.15),
              shape = 16, position = position_jitter(0.2),
              size = 2.5, alpha = 0.5) +
  theme_minimal() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.ticks.y = element_line(size = 0.8),
    axis.ticks.length = unit(3, "pt"),
    legend.position = "none",
    aspect.ratio = 1,
  ) +
  labs(title = "小提琴图（左）+ 散点图（右）", x = "类别", y = "数值") +
  scale_fill_manual(values = my_colors) +
  scale_color_manual(values = my_colors) +
  scale_x_continuous(
    breaks = 1:length(levels(df_long$Category)),
    labels = levels(df_long$Category)
  ) +
  coord_cartesian(ylim = c(0, 0.05))  # 显示限制在0~100

# 显示图形
print(p)
