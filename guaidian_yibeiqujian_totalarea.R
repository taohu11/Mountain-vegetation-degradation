library(readxl)
library(ggplot2)
library(mgcv)
library(dplyr)

# 读取数据
alldata1 <- read_excel("D:/37_Phd_thesis/0_Chapter3/4.3_mountain_species_loss/Excel/South_America_reptile.xlsx",
                       sheet = "Sheet1", col_names = TRUE)

# 拟合 GAM 模型
gam_model <- gam(TotalArea ~ s(Elevation, bs = "cs"), data = alldata1)

# 生成1米间隔的拟合值序列
elevation_seq <- seq(floor(min(alldata1$Elevation)), ceiling(max(alldata1$Elevation)), by = 1)
fit_values <- predict(gam_model, newdata = data.frame(Elevation = elevation_seq))

# 修正后的峰值检测函数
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

# 找到所有峰值点
peak_indices <- find_peaks(fit_values, m = 3)
peak_elevations <- elevation_seq[peak_indices]
peak_values <- fit_values[peak_indices]

# 创建峰值数据框
peak_points <- data.frame(
  Elevation = peak_elevations,
  TotalArea = peak_values
)

# 计算拟合值的均值和标准差，设定阈值
fit_mean <- mean(fit_values)
fit_sd <- sd(fit_values)
threshold <- fit_mean + fit_sd
cat(sprintf("拟合值均值: %.5f, 标准差: %.5f, 阈值: %.5f\n", fit_mean, fit_sd, threshold))

# 找出显著峰值（超过阈值）
significant_peaks <- peak_points[peak_points$TotalArea > threshold, ]

# 打印显著峰值海拔值
cat("\n显著峰值海拔值 (超过阈值):\n")
if(nrow(significant_peaks) > 0) {
  print(significant_peaks$Elevation)
} else {
  cat("没有超过阈值的显著峰值\n")
}

# 合并连续的海拔区间（间隔>1米分段）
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

# 绘图
p <- ggplot(alldata1, aes(x = Elevation, y = TotalArea)) +
  # 阴影：高于阈值的连续区间
  {if(nrow(highlight_ranges) > 0)
    geom_rect(data = highlight_ranges,
              aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
              inherit.aes = FALSE,
              fill = "#eddcd2", alpha = 0.4)} +
  # 散点
  geom_point(color = "darkcyan", size = 3, alpha = 0.6) +
  # 拟合曲线
  geom_line(data = data.frame(Elevation = elevation_seq, fit = fit_values),
            aes(x = Elevation, y = fit),
            color = "black", size = 1.5) +
  # 阈值线
  geom_hline(yintercept = threshold, linetype = "dashed", color = "#fb8500", size = 1) +
  # 标记显著峰值点 - 改为竖直线
  {if(nrow(significant_peaks) > 0)
    geom_vline(data = significant_peaks, aes(xintercept = Elevation),
               color = "red", linetype = "solid", size = 1)} +
  # 在峰值处添加海拔标签
  {if(nrow(significant_peaks) > 0)
    geom_text(data = significant_peaks, 
              aes(x = Elevation, y = max(fit_values)*0.95, 
                  label = paste0(round(Elevation,0),"m")),
              color = "red", size = 5, vjust = 0)} +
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

print(p)

# 输出结果
cat("\n检测到的所有峰值点:\n")
print(peak_points)

cat("\n超过拟合值均值+1倍标准差阈值的显著峰值:\n")
if(nrow(significant_peaks) > 0) {
  print(significant_peaks)
} else {
  cat("没有超过阈值的显著峰值\n")
}

# 输出超过阈值的海拔区间
cat("\n超过拟合值均值+1倍标准差阈值的海拔区间:\n")
if(nrow(highlight_ranges) > 0) {
  print(highlight_ranges)
} else {
  cat("没有超过阈值的连续海拔区间\n")
}

# 模型摘要
summary(gam_model)
