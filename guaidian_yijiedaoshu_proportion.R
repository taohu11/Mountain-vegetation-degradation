library(readxl)
library(ggplot2)
library(mgcv)
library(dplyr)
library(numDeriv)

# 读取数据
alldata1 <- read_excel("D:/37_Phd_thesis/0_Chapter1/Section_25/Results/NPP_Pyramid_elevation_sen_area_results.xlsx",
                       sheet = "Sheet1", col_names = TRUE)

# 拟合 GAM 模型
gam_model <- gam(Proportion ~ s(Elevation, bs = "cs"), data = alldata1)

# 生成用于预测的新 Elevation 序列
elevation_seq_full <- seq(min(alldata1$Elevation), max(alldata1$Elevation), length.out = 500)
predicted_full <- predict(gam_model, newdata = data.frame(Elevation = elevation_seq_full), type = "response")

# 去除拟合曲线最前面和最后面 y < 0 的部分
first_valid <- min(which(predicted_full >= 0))
last_valid  <- max(which(predicted_full >= 0))
elevation_seq <- elevation_seq_full[first_valid:last_valid]
predicted_values <- predicted_full[first_valid:last_valid]

# 计算一阶导数
first_derivative <- grad(
  function(x) predict(gam_model, newdata = data.frame(Elevation = x), type = "response"),
  elevation_seq
)

# 识别极大值与极小值
sign_first <- sign(first_derivative)
sign_change <- diff(sign_first)
peak_idx_all <- which(sign_change == -2) + 1
valley_idx_all <- which(sign_change == 2) + 1

# 用极小值构成分段边界（包含首尾）
valley_boundaries <- sort(c(1, valley_idx_all, length(elevation_seq)))

# 初始化存储表
peak_points_all <- data.frame()
left_max_all     <- data.frame()
right_max_all    <- data.frame()

# 遍历每段并寻找峰值及其导数极值点
for (i in seq_len(length(valley_boundaries) - 1)) {
  start_idx <- valley_boundaries[i]
  end_idx   <- valley_boundaries[i + 1]
  segment_idxs <- start_idx:end_idx
  
  segment_peak_idxs <- intersect(peak_idx_all, segment_idxs)
  if (length(segment_peak_idxs) == 0) next
  
  for (pk in segment_peak_idxs) {
    peak_points_all <- rbind(peak_points_all, data.frame(
      Elevation = elevation_seq[pk],
      Proportion = predicted_values[pk]
    ))
    
    if (pk > start_idx) {
      left_idxs <- start_idx:(pk - 1)
      lm <- left_idxs[which.max(abs(first_derivative[left_idxs]))]
      left_max_all <- rbind(left_max_all, data.frame(
        Elevation = elevation_seq[lm],
        Proportion = predicted_values[lm]
      ))
    }
    
    if (pk < end_idx) {
      right_idxs <- (pk + 1):end_idx
      rm <- right_idxs[which.max(abs(first_derivative[right_idxs]))]
      right_max_all <- rbind(right_max_all, data.frame(
        Elevation = elevation_seq[rm],
        Proportion = predicted_values[rm]
      ))
    }
  }
}

valley_points <- data.frame(
  Elevation = elevation_seq[valley_idx_all],
  Proportion = predicted_values[valley_idx_all]
)

# 绘图
p <- ggplot(alldata1, aes(x = Elevation, y = Proportion)) +
  geom_col(fill = "lightblue", color = "lightblue", alpha = 0.9, width = 1.5) +
  geom_point(colour = "darkcyan", size = 2, alpha = 0.7) +
  geom_smooth(method = 'gam', formula = y ~ s(x, bs = "cs"), colour = "black") +
  
  geom_point(data = valley_points, aes(x = Elevation, y = Proportion), 
             shape = 21, fill = "#fb8500", color = "black", size = 3) +
  geom_text(data = valley_points, aes(x = Elevation, y = Proportion, label = round(Elevation, 1)), 
            color = "#fb8500", vjust = -1, size = 5) +
  
  geom_vline(data = peak_points_all, aes(xintercept = Elevation), 
             linetype = "dashed", color = "#fb8500", size = 1) +
  geom_text(data = peak_points_all, aes(x = Elevation, y = Proportion, label = round(Elevation, 1)), 
            color = "#fb8500", vjust = -1, size = 5) +
  
  geom_vline(data = left_max_all, aes(xintercept = Elevation), 
             linetype = "dashed", color = "#e5989b", size = 1) +
  geom_text(data = left_max_all, aes(x = Elevation, y = Proportion, label = round(Elevation, 1)), 
            color = "#e5989b", vjust = -1, size = 5) +
  
  geom_vline(data = right_max_all, aes(xintercept = Elevation), 
             linetype = "dashed", color = "#457B9D", size = 1) +
  geom_text(data = right_max_all, aes(x = Elevation, y = Proportion, label = round(Elevation, 1)), 
            color = "#457B9D", vjust = -1, size = 5) +
  
  xlab(expression(paste("Elevation (m)"))) +
  ylab("Proportion") +
  theme(
    axis.text = element_text(colour = "black", size = 15),
    axis.title = element_text(colour = "black", size = 15),
    panel.background = element_rect(fill = "transparent", colour = "black", size = 1.5),
    aspect.ratio = 3/4.5
  )

print(p)

# 输出识别结果
cat("识别到极小值（谷值）：\n"); print(valley_points)
cat("识别到分段内的峰值：\n"); print(peak_points_all)
cat("峰值左侧最大导数点（红色）：\n"); print(left_max_all)
cat("峰值右侧最大导数点（蓝色）：\n"); print(right_max_all)

# 输出 GAM 模型的 EDF 和 p 值
gam_summary <- summary(gam_model)
edf_value <- gam_summary$s.table[1, "edf"]
p_value <- gam_summary$s.table[1, "p-value"]

cat("\nGAM 模型平滑项的统计结果：\n")
cat(sprintf("EDF (有效自由度): %.3f\n", edf_value))
cat(sprintf("p-value (显著性): %.5f\n", p_value))
