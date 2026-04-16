# =======================
# 基于 GAM 的海拔-因子关系分析
# 变量: Elevation_m, Factor_percent
# =======================

# 加载必要的库
library(readxl)
library(ggplot2)
library(mgcv)
library(dplyr)

# 1. 读取数据 (请确保 Excel 中包含 Elevation_m 和 Factor_percent 这两列)
alldata1 <- read_excel("D:/37_Phd_thesis/0_Chapter2/3.5.3/LAI_L_elevation_social1.xlsx")

# 2. 拟合 GAM 模型 (变量名已修改)
gam_model <- gam(Factor_percent ~ s(Elevation_m, bs = "cs"), data = alldata1)

# 3. 生成预测数据和置信区间
# 注意：这里 seq 的范围基于 Elevation_m
elevation_seq <- seq(floor(min(alldata1$Elevation_m)), ceiling(max(alldata1$Elevation_m)), by = 1)

# 注意：newdata 的列名必须与模型中的自变量名称完全一致 (Elevation_m)
pred_data <- data.frame(Elevation_m = elevation_seq) 

predictions <- predict(gam_model, newdata = pred_data, se.fit = TRUE)
pred_data$fit <- predictions$fit
pred_data$se <- predictions$se.fit
pred_data$lower_ci <- pred_data$fit - 2 * pred_data$se
pred_data$upper_ci <- pred_data$fit + 2 * pred_data$se
fit_values <- pred_data$fit

# 4. 定义峰值检测函数 (保持不变)
find_peaks <- function(x, m = 3) {
  shape <- diff(sign(diff(x, na.pad = FALSE)))
  pks <- sapply(which(shape < 0), FUN = function(i) {
    z <- i - m + 1
    z <- ifelse(z > 0, z, 1)
    w <- i + m + 1
    w <- ifelse(w < length(x), w, length(x))
    if(all(x[c(z:i, (i+2):w)] <= x[i+1])) return(i + 1) else return(numeric(0))
  })
  unlist(pks)
}

# 5. 寻找峰值
peak_indices <- find_peaks(fit_values, m = 3)
# 结果数据框列名也相应修改
peak_points <- data.frame(
  Elevation_m = elevation_seq[peak_indices],
  Factor_percent = fit_values[peak_indices]
)

# 6. 计算80%分位阈值
threshold <- quantile(fit_values, probs = 0.80, na.rm = TRUE)
cat(sprintf("排名前20%%的阈值 (80%%分位数): %.5f\n", threshold))

# 7. 显著峰值 (使用新的列名 Factor_percent 筛选)
significant_peaks <- peak_points[peak_points$Factor_percent > threshold, ]

# 8. 提取高于阈值的连续区间
above_threshold <- elevation_seq[fit_values > threshold]
highlight_ranges <- data.frame()
if(length(above_threshold) > 0) {
  breaks <- c(0, which(diff(above_threshold) > 1), length(above_threshold))
  for(i in 2:length(breaks)) {
    start <- above_threshold[breaks[i-1] + 1]
    end <- above_threshold[breaks[i]]
    highlight_ranges <- rbind(highlight_ranges, data.frame(xmin = start, xmax = end))
  }
}

# --- 新增：生成区间标签 ---
if(nrow(highlight_ranges) > 0) {
  highlight_ranges$label <- paste0(round(highlight_ranges$xmin), "–", round(highlight_ranges$xmax), " m")
  highlight_ranges$xpos <- (highlight_ranges$xmin + highlight_ranges$xmax) / 2
  highlight_ranges$ypos <- max(fit_values, na.rm = TRUE) * 1.02  # 在曲线上方一点
}

# 9. 绘图 (aes 映射已更新)
p <- ggplot(alldata1, aes(x = Elevation_m, y = Factor_percent)) +
  # 区间阴影
  {if(nrow(highlight_ranges) > 0)
    geom_rect(data = highlight_ranges,
              aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
              inherit.aes = FALSE,
              fill = "#eddcd2", alpha = 0.4)} +
  
  # 散点图
  geom_point(color = "darkcyan", size = 3, alpha = 0.6) +
  
  # 置信区间带
  geom_ribbon(data = pred_data,
              aes(x = Elevation_m, ymin = lower_ci, ymax = upper_ci),
              fill = "grey70", alpha = 0.5, inherit.aes = FALSE) +
  
  # 拟合曲线
  geom_line(data = pred_data,
            aes(x = Elevation_m, y = fit),
            color = "black", size = 1.5, inherit.aes = FALSE) +
  
  # 阈值线
  geom_hline(yintercept = threshold, linetype = "dashed", color = "#fb8500", size = 1) +
  
  # 显著峰值竖线
  {if(nrow(significant_peaks) > 0)
    geom_vline(data = significant_peaks, aes(xintercept = Elevation_m),
               color = "red", linetype = "solid", size = 1)} +
  
  # 显著峰值文字标签
  {if(nrow(significant_peaks) > 0)
    geom_text(data = significant_peaks,
              aes(x = Elevation_m, y = max(fit_values, na.rm = TRUE) * 0.95,
                  label = paste0(round(Elevation_m, 0), " m")),
              color = "red", size = 5, vjust = 0)} +
  
  # 区间范围文字标签
  {if(nrow(highlight_ranges) > 0)
    geom_text(data = highlight_ranges,
              aes(x = xpos, y = ypos, label = label),
              color = "#6b705c", size = 5, fontface = "bold")} +
  
  # 坐标轴标签 (根据新变量名更新)
  xlab("Elevation (m)") +
  ylab("Factor (%)") + 
  coord_cartesian(ylim = c(0, 80))+

  
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "none",
    panel.background = element_rect(fill = "transparent", colour = NA),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.ticks = element_line(color = "black"),
    axis.ticks.length = unit(0.3, "cm"),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    aspect.ratio = 3 / 4.5
  )

print(p)

# 输出结果
cat("\n检测到的所有峰值点:\n")
print(peak_points)
cat("\n超过80%分位数阈值的显著峰值:\n")
print(significant_peaks)
cat("\n超过80%分位数阈值的海拔区间:\n")
print(highlight_ranges)

# 模型摘要
summary(gam_model)