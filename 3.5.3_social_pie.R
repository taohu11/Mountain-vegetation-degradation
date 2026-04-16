library(readxl)
library(ggplot2)

# 读取 CSV
df <- read.csv("D:/37_Phd_thesis/0_Chapter2/3.5_clip/LAI/H_Dominant_Driver_Spatial.csv")

# =============================
# 🎨 图中 12 个类别的颜色（与你图片一致）
# =============================
my_colors <- c(
  "Cropland_expansion" = "#E63946",  # 红色  耕地扩张
  "dem"                = "#457B9D",  # 浅蓝  高程
  "flood"              = "#1d3557",  # 深蓝  洪水
  "graze"              = "#2a9d8f",  # 绿色  放牧强度变化
  "mine"               = "#6d6875",  # 灰紫  矿区
  "Pop_sen"            = "#f4a261",  # 橙黄  人口变化
  "pre_mean"           = "#e9c46a",  # 黄   年均降水
  "pre_sen"            = "#F1FAEE",  # 棕   降水变化率
  "slope"              = "#2ec4b6",  # 蓝绿  坡度
  "tem_sen"            = "#219ebc",  # 蓝灰  温度变化率
  "temp_mean"          = "#feeafa",  # 金黄  年均温
  "Urban_expansion"    = "#ff9f1c"   # 橙   城市扩张
)

# =============================
# 🍰 画饼图
# =============================
ggplot(df, aes(x = "", y = Proportion, fill = pa_id)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  scale_fill_manual(values = my_colors) +
  theme_void() +
  theme(
    legend.title = element_blank(),
    legend.text = element_text(size = 14)
  )
