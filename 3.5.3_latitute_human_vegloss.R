library(raster)
library(ggplot2)
library(dplyr)
library(readr)
library(purrr)

# -------------------------------------------------------------------------
# 1. 编写一个函数：用于读取单个 TIF、计算不同纬度比例并进行 LOESS 拟合
# -------------------------------------------------------------------------
process_tif <- function(file_path, category_name, span_val = 0.3) {
  cat("正在处理:", category_name, "...\n")
  
  # 读取栅格
  r <- raster(file_path)
  
  # 使用 rasterToPoints 强制获取含有坐标的点矩阵
  p_matrix <- rasterToPoints(r)
  df <- as.data.frame(p_matrix)
  
  # 检查栅格中是否真的提取到了数据
  if(nrow(df) == 0) {
    warning(paste(category_name, "提取到的数据为空（可能全为NA），跳过该图层。"))
    return(data.frame()) # 返回空数据框防止后续报错
  }
  
  # 强制重命名列，严格保证前三列分别是经度(x)、纬度(y)和栅格值(value)
  colnames(df)[1:3] <- c("x", "y", "value")
  
  # 数据清洗与纬度带统计
  summary_by_lat <- df %>%
    mutate(lat_band = floor(y)) %>%
    group_by(lat_band) %>%
    summarise(
      total_pixels = n(), 
      pixels_1 = sum(value == 1, na.rm = TRUE), 
      proportion = pixels_1 / total_pixels, 
      .groups = "drop"
    ) %>%
    rename(y = lat_band) %>%
    # =========================================================================
  # 【新增】：在这里增加 proportion > 0，直接剔除比例为 0 的点
  # =========================================================================
  filter(!is.na(proportion) & !is.infinite(proportion) & proportion > 0) %>%
    arrange(y)
  
  # =========================================================================
  # 剔除三倍标准差 (3-Sigma) 异常值
  # =========================================================================
  if(nrow(summary_by_lat) > 2) {
    mean_prop <- mean(summary_by_lat$proportion, na.rm = TRUE)
    sd_prop <- sd(summary_by_lat$proportion, na.rm = TRUE)
    
    # 打印剔除前的数据点数
    orig_n <- nrow(summary_by_lat)
    
    # 保留均值 ± 3倍标准差范围内的数据
    if(!is.na(sd_prop) && sd_prop > 0) {
      summary_by_lat <- summary_by_lat %>%
        filter(abs(proportion - mean_prop) <= 3 * sd_prop)
      
      # 打印剔除结果提示
      removed_n <- orig_n - nrow(summary_by_lat)
      if(removed_n > 0) {
        cat("  ->", category_name, "剔除了", removed_n, "个 3-Sigma 异常数据点。\n")
      }
    }
  }
  # =========================================================================
  
  # 检查数据量以防 LOESS 报错
  if(nrow(summary_by_lat) < 5) {
    warning(paste(category_name, "数据点太少，无法进行 LOESS 拟合。"))
    summary_by_lat <- summary_by_lat %>%
      mutate(loess_fit = NA, se_fit = NA, ci_low = NA, ci_high = NA, Income_Group = category_name)
    return(summary_by_lat)
  }
  
  # LOESS 拟合
  loess_fit <- loess(proportion ~ y, data = summary_by_lat, span = span_val)
  loess_pred <- predict(loess_fit, se = TRUE)
  
  # 整理拟合数据并打上类别标签
  summary_by_lat <- summary_by_lat %>%
    mutate(
      loess_fit = loess_pred$fit,
      se_fit = ifelse(is.na(loess_pred$se.fit), 0, loess_pred$se.fit),
      ci_low = loess_fit - 1.96 * se_fit,
      ci_high = loess_fit + 1.96 * se_fit,
      Income_Group = category_name
    )
  
  return(summary_by_lat)
}

# -------------------------------------------------------------------------
# 2. 批量处理四个类别的数据
# -------------------------------------------------------------------------
tif_files <- list(
  "High Income"         = "D:/37_Phd_thesis/0_Chapter2/3.5.3/kNDVI_income_groups/H_Ecological_0_Social_1.tif",
  "Upper-Middle Income" = "D:/37_Phd_thesis/0_Chapter2/3.5.3/kNDVI_income_groups/UM_Ecological_0_Social_1.tif",
  "Lower-Middle Income" = "D:/37_Phd_thesis/0_Chapter2/3.5.3/kNDVI_income_groups/LM_Ecological_0_Social_1.tif",
  "Low Income"          = "D:/37_Phd_thesis/0_Chapter2/3.5.3/kNDVI_income_groups/L_Ecological_0_Social_1.tif"
)

# 批量应用函数，并将结果合并成一个大 DataFrame
all_data <- purrr::imap_dfr(tif_files, ~process_tif(.x, .y, span_val = 0.3))

# 将 Income_Group 转为因子对象，用于控制图例的显示顺序
all_data$Income_Group <- factor(all_data$Income_Group, 
                                levels = c("High Income", "Upper-Middle Income", 
                                           "Lower-Middle Income", "Low Income"))

# 保存合并后的统计结果
write_csv(all_data, "D:/37_Phd_thesis/0_Chapter1/Income_Proportion_by_Latitude_loess_CI.csv")


# -------------------------------------------------------------------------
# 3. 多类别数据可视化
# -------------------------------------------------------------------------
# 自定义四个类别的配色 
my_colors <- c("High Income" = "#E63946",         # 红色系
               "Upper-Middle Income" = "#F4A261", # 橙色系
               "Lower-Middle Income" = "#E9C46A", # 黄色系
               "Low Income" = "#2A9D8F")          # 蓝绿色系

p <- ggplot(all_data, aes(y = y, group = Income_Group, color = Income_Group, fill = Income_Group)) +
  geom_ribbon(aes(xmin = ci_low, xmax = ci_high), alpha = 0.2, color = NA) +
  geom_path(aes(x = loess_fit), linewidth = 1.2) +
  geom_point(aes(x = proportion), size = 1.2, alpha = 0.4) +
  
  theme_classic() +
  geom_vline(xintercept = 0, color = "black", linetype = "dashed", linewidth = 0.8) +
  
  coord_cartesian(xlim = c(0, 1), expand = FALSE) + 
  scale_x_continuous(breaks = seq(0, 1, 0.25)) +
  scale_y_continuous(breaks = c(60, 30, 0, -30, -60)) +
  
  scale_color_manual(values = my_colors) +
  scale_fill_manual(values = my_colors) +
  
  theme(
    panel.background = element_rect(fill = "white", color = "black"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
    axis.title = element_blank(),
    axis.text.y = element_text(size = 10, family = "serif"),
    axis.text.x = element_text(size = 10, family = "serif"),
    axis.line = element_blank(),
    aspect.ratio = 2, 
    text = element_text(family = "serif"),
    legend.position = "right",
    legend.title = element_blank(),
    legend.text = element_text(size = 10, family = "serif"),
    legend.key = element_rect(fill = "white")
  )

print(p)