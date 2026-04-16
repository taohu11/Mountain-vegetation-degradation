# 加载必要的库
library(readxl)
library(ggplot2)
library(mgcv)
library(dplyr)

# 1. 读取数据
# !!! 请确保将文件路径修改为您自己的文件路径 !!!
alldata1 <- read_excel("D:/37_Phd_thesis/0_Chapter2/Elevation_change/Excel/Urban_expansion.xlsx")

# --- 【核心修改1：过滤5000m以上的数据】---
# 只保留海拔 <= 5000 的数据参与后续所有计算和建模
alldata1 <- alldata1 %>% 
  filter(Elevation <= 5000)

# 2. 拟合 GAM 模型 (现在使用的是过滤后的数据)
gam_model <- gam(ValuePerPixel ~ s(Elevation, bs = "cs"), data = alldata1)

# 3. 生成用于预测的平滑海拔序列及置信区间
# 序列范围也自动限制在过滤后的数据范围内 (即max不会超过5000)
elevation_seq <- seq(floor(min(alldata1$Elevation)), ceiling(max(alldata1$Elevation)), by = 1)

# 创建用于预测的新数据框
pred_data <- data.frame(Elevation = elevation_seq)

# 预测时请求标准误 (se.fit = TRUE)
predictions <- predict(gam_model, newdata = pred_data, se.fit = TRUE)

# 将预测结果和标准误合并到数据框中
pred_data$fit <- predictions$fit
pred_data$se <- predictions$se.fit

# 计算2倍标准误的置信区间 (近似95% CI)
pred_data$lower_ci <- pred_data$fit - (2 * pred_data$se)
pred_data$upper_ci <- pred_data$fit + (2 * pred_data$se)

# 提取 fit_values
fit_values <- pred_data$fit

# 4. 定义峰值检测函数
find_peaks <- function(x, m = 3) {
  shape <- diff(sign(diff(x, na.pad = FALSE)))
  pks <- sapply(which(shape < 0), FUN = function(i) {
    z <- i - m + 1
    z <- ifelse(z > 0, z, 1)
    w <- i + m + 1
    w <- ifelse(w < length(x), w, length(x))
    if(all(x[c(z:i, (i+2):w)] <= x[i+1])) return(i + 1) else return(numeric(0))
  })
  pks <- unlist(pks)
  pks
}

# 5. 找到平滑曲线上的所有峰值点
peak_indices <- find_peaks(fit_values, m = 3)
peak_elevations <- elevation_seq[peak_indices]
peak_values <- fit_values[peak_indices]

# 创建峰值数据框
peak_points <- data.frame(
  Elevation = peak_elevations,
  ValuePerPixel = peak_values # 修正列名一致性
)

# 6. 计算阈值：使用分位数确定前20%的阈值
threshold <- quantile(fit_values, probs = 0.80, na.rm = TRUE)
cat(sprintf("排名前20%%的阈值 (80%%分位数): %.5f\n", threshold))

# 7. 找出显著峰值（超过新阈值的峰值）
significant_peaks <- peak_points[peak_points$ValuePerPixel > threshold, ]

# 8. 合并高于阈值的连续海拔区间
above_threshold <- elevation_seq[fit_values > threshold]
if(length(above_threshold) > 0) {
  breaks <- c(0, which(diff(above_threshold) > 1), length(above_threshold))
  highlight_ranges <- data.frame()
  for(i in 2:length(breaks)) {
    start <- above_threshold[breaks[i-1] + 1]
    end <- above_threshold[breaks[i]]
    highlight_ranges <- rbind(highlight_ranges, 
                              data.frame(xmin = start, xmax = end))
  }
} else {
  highlight_ranges <- data.frame(xmin = numeric(), xmax = numeric())
}

# --- 【核心修改2：准备右上角显示的文本】---
range_text <- ""
if(nrow(highlight_ranges) > 0) {
  # 将区间拼接成字符串，例如: "Ranges: 100-200m, 500-600m"
  ranges_str <- paste(
    apply(highlight_ranges, 1, function(row) paste0(row["xmin"], "-", row["xmax"], "m")),
    collapse = "\n"
  )
  range_text <- paste0("Identified Ranges (>80%):\n", ranges_str)
} else {
  range_text <- "No significant ranges detected"
}

# 9. 绘图
p <- ggplot(alldata1, aes(x = Elevation, y = ValuePerPixel)) +
  # 阴影：高于阈值的连续区间
  {if(nrow(highlight_ranges) > 0)
    geom_rect(data = highlight_ranges,
              aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
              inherit.aes = FALSE,
              fill = "#eddcd2", alpha = 0.4)} +
  # 散点
  geom_point(color = "darkcyan", size = 3, alpha = 0.6) +
  
  # 置信区间阴影
  geom_ribbon(data = pred_data,
              aes(x = Elevation, ymin = lower_ci, ymax = upper_ci),
              fill = "grey70", alpha = 0.5, inherit.aes = FALSE) +
  
  # 拟合曲线
  geom_line(data = pred_data,
            aes(x = Elevation, y = fit),
            color = "black", size = 1.5, inherit.aes = FALSE) +
  
  # 阈值线
  geom_hline(yintercept = threshold, linetype = "dashed", color = "#fb8500", size = 1) +
  
  # 标记显著峰值点
  {if(nrow(significant_peaks) > 0)
    geom_vline(data = significant_peaks, aes(xintercept = Elevation),
               color = "red", linetype = "solid", size = 1)} +
  
  # 在峰值处添加海拔标签
  {if(nrow(significant_peaks) > 0)
    geom_text(data = significant_peaks, 
              aes(x = Elevation, y = max(fit_values, na.rm = TRUE) * 0.95, 
                  label = paste0(round(Elevation,0),"m")),
              color = "red", size = 5, vjust = 0)} +
  
  # --- 【核心修改2：在右上角显示海拔范围文本】---
  # x = Inf, y = Inf 表示右上角，hjust=1, vjust=1 调整对齐方式
  annotate("text", x = Inf, y = Inf, label = range_text,
           hjust = 1.1, vjust = 1.5, size = 4, color = "black", fontface = "bold") +
  
  xlab("Elevation (m)") +
  ylab("Cropland expansion area") +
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

# 显示图表
print(p)

# 10. 输出结果到控制台
cat("\n检测到的所有峰值点:\n")
print(peak_points)

cat("\n超过80%分位数阈值的显著峰值:\n")
if(nrow(significant_peaks) > 0) {
  print(significant_peaks)
} else {
  cat("没有超过阈值的显著峰值\n")
}

cat("\n超过80%分位数阈值的海拔区间:\n")
if(nrow(highlight_ranges) > 0) {
  print(highlight_ranges)
} else {
  cat("没有超过阈值的连续海拔区间\n")
}