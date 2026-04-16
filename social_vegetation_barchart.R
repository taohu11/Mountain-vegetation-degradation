library(ggplot2)
library(dplyr)
library(readxl)

# =======================================================
# 1. 读取数据
# =======================================================
raw_data <- read_excel("D:/37_Phd_thesis/0_Chapter2/Social_ecological_vegetation_related/mountain_proportion_figure.xlsx",
                       sheet = "HFP_LAI")

# =======================================================
# 2. 数据处理
# =======================================================

plot_data <- raw_data %>%
  filter(!is.na(`United Nations`), !is.na(Proportion)) %>%
  mutate(`United Nations` = factor(`United Nations`, levels = c("H", "UM", "LM", "L"))) %>%
  arrange(`United Nations`, Proportion) %>%
  mutate(x_id = row_number())

# --- 计算辅助数据 ---

group_stats <- plot_data %>%
  group_by(`United Nations`) %>%
  summarise(
    min_id = min(x_id),
    max_id = max(x_id),
    center_id = mean(x_id),
    
    # 按照之前的确认，使用单C的 Country
    sum_lai = sum(`Country_vegetation_loss`, na.rm = TRUE),      
    sum_social = sum(`social_vegetation_degra`, na.rm = TRUE), 
    
    calc_ratio = sum_social / sum_lai
  ) %>%
  mutate(label_text = paste0(round(calc_ratio * 100, 2), "%"))

# 提取背景阴影
rect_data <- group_stats %>%
  filter(as.numeric(`United Nations`) %in% c(1, 3)) %>% 
  mutate(xmin = min_id - 0.5, xmax = max_id + 0.5)

# =======================================================
# 3. 绘图
# =======================================================

custom_colors <- c("H" = "#DC3945", "UM" = "#9CD3DB", "LM" = "#36759F", "L" = "#DCC1A8")

p <- ggplot() +
  # 1. 背景阴影
  geom_rect(data = rect_data,
            aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
            fill = "grey85", alpha = 0.6) +
  
  # 2. 条形图主体
  geom_col(data = plot_data,
           aes(x = x_id, y = Proportion, fill = `United Nations`),
           width = 1) + 
  
  # 3. 100% 虚线
  geom_hline(yintercept = 100, linetype = "dotted", color = "grey40", linewidth = 0.8) +
  
  # 4. 顶部标签 (使用 sans 避免 Windows 报错)
  geom_text(data = group_stats,
            aes(x = center_id, y = 95, label = label_text), 
            family = "sans", fontface = "bold", size = 5) +
  
  # 5. 样式设置
  scale_fill_manual(values = custom_colors) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, 100), breaks = c(0, 25, 50, 75, 100)) +
  scale_x_continuous(expand = c(0, 0)) +
  
  theme_classic(base_size = 14) +
  theme(
    # --- 核心修改：锁定高宽比为 3:4 (即 0.75) ---
    aspect.ratio = 3/4, 
    
    text = element_text(family = "sans"), # 字体设为 sans
    legend.position = "none",
    
    # X轴
    axis.line.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.x = element_blank(),
    axis.title.x = element_text(face = "bold", size = 16, margin = margin(t = 10)),
    
    # Y轴
    axis.text.y = element_text(face = "bold", color = "black"),
    axis.title.y = element_blank(),
    
    # 边框
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1.2),
    plot.margin = margin(10, 10, 10, 10)
  ) +
  labs(x = "Countries in four income levels")

# 显示图片
print(p)