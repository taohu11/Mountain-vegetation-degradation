# =======================
# 基于 GAM 的海拔 - Proportion 关系分析
# 变量: Elevation, Proportion
# 筛选: Proportion > 0 且 0 < Elevation <= 6000
# 设置: 高宽比 3:4
# =======================

library(readxl)
library(ggplot2)
library(mgcv)
library(dplyr)

# 1. 读取数据并筛选
alldata1 <- read_excel("D:/37_Phd_thesis/0_Chapter2/3.5.3/kNDVI_Whole_elevation_social.xlsx")

# 修改点1：增加 Elevation <= 6000 的筛选条件
alldata1 <- alldata1 %>% 
  filter(Proportion > 0 & Elevation > 0 & Elevation <= 6000)

# 2. 拟合 GAM 模型
gam_model <- gam(Proportion ~ s(Elevation, bs = "cs"), data = alldata1)

# 3. 生成预测数据与置信区间
# 序列会自动限制在 0-6000 范围内
elevation_seq <- seq(floor(min(alldata1$Elevation)), 
                     ceiling(max(alldata1$Elevation)), 
                     by = 1)

pred_data <- data.frame(Elevation = elevation_seq)
preds <- predict(gam_model, newdata = pred_data, se.fit = TRUE)

pred_data$fit <- preds$fit
pred_data$se <- preds$se.fit
pred_data$lower_ci <- pred_data$fit - 2 * pred_data$se
pred_data$upper_ci <- pred_data$fit + 2 * pred_data$se

fit_values <- pred_data$fit

# 4. 峰值检测函数
find_peaks <- function(x, m = 3) {
  shape <- diff(sign(diff(x, na.pad = FALSE)))
  pks <- sapply(which(shape < 0), FUN = function(i) {
    z <- max(1, i - m + 1)
    w <- min(length(x), i + m + 1)
    if(all(x[c(z:i, (i+2):w)] <= x[i+1])) return(i + 1)
    return(numeric(0))
  })
  unlist(pks)
}

# 5. 查找峰值
peak_indices <- find_peaks(fit_values, m = 3)
peak_points <- data.frame(
  Elevation = elevation_seq[peak_indices],
  Proportion = fit_values[peak_indices]
)

# 6. 计算 80% 分位阈值
threshold <- quantile(fit_values, probs = 0.80, na.rm = TRUE)
cat(sprintf("80%%分位阈值: %.5f\n", threshold))

# 7. 显著峰值
significant_peaks <- peak_points %>% filter(Proportion > threshold)

# 8. 连续区间提取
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

# 添加区间标签
if(nrow(highlight_ranges) > 0) {
  highlight_ranges$label <- paste0(round(highlight_ranges$xmin), "–", 
                                   round(highlight_ranges$xmax), " m")
  highlight_ranges$xpos <- (highlight_ranges$xmin + highlight_ranges$xmax) / 2
  highlight_ranges$ypos <- max(fit_values, na.rm = TRUE) * 1.02
}

# 9. 绘图
p <- ggplot(alldata1, aes(x = Elevation, y = Proportion)) +
  
  # 区间高亮
  {if(nrow(highlight_ranges) > 0)
    geom_rect(data = highlight_ranges,
              aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
              fill = "#eddcd2", alpha = 0.4, inherit.aes = FALSE)} +
  
  geom_point(color = "darkcyan", size = 3, alpha = 0.6) +
  
  geom_ribbon(data = pred_data,
              aes(x = Elevation, ymin = lower_ci, ymax = upper_ci),
              fill = "grey70", alpha = 0.4, inherit.aes = FALSE) +
  
  geom_line(data = pred_data,
            aes(x = Elevation, y = fit),
            color = "black", size = 1.5) +
  
  geom_hline(yintercept = threshold, linetype = "dashed",
             color = "#fb8500", size = 1) +
  
  # 峰值线和标注
  {if(nrow(significant_peaks) > 0)
    geom_vline(data = significant_peaks,
               aes(xintercept = Elevation),
               color = "red", size = 1)} +
  
  {if(nrow(significant_peaks) > 0)
    geom_text(data = significant_peaks,
              aes(x = Elevation, y = max(fit_values) * 0.95,
                  label = paste0(round(Elevation), " m")),
              color = "red", size = 5)} +
  
  # 阈值区间标签
  {if(nrow(highlight_ranges) > 0)
    geom_text(data = highlight_ranges,
              aes(x = xpos, y = ypos, label = label),
              color = "#6b705c", size = 5, fontface = "bold")} +
  
  labs(x = "Elevation (m)",
       y = "Proportion") +
  
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "none",
    axis.ticks = element_line(color = "black"),
    axis.ticks.length = unit(0.3, "cm"),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    panel.grid = element_blank(),
    # 修改点2：设置高宽比为 3:4 (0.75)
    aspect.ratio = 3/4  
  )

print(p)

# 输出结果
cat("\n所有峰值点：\n")
print(peak_points)

cat("\n显著峰值（超过80%阈值）：\n")
print(significant_peaks)

cat("\n高于80%阈值的连续海拔区间：\n")
print(highlight_ranges)

# 模型摘要
summary(gam_model)

# 如果需要保存为特定尺寸（建议也保持 3:4 的比例，例如 8x6 inch）
# ggsave("GAM_Elevation_Proportion.pdf", p, width = 8, height = 6)