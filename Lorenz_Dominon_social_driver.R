# 加载所需包
library(readxl)
library(ggplot2)

# 自定义函数：计算集中指数
concentration_index <- function(health_values, ses_values) {
  h <- as.numeric(health_values)
  ses <- as.numeric(ses_values)
  
  n <- length(h)
  if (n == 0 || mean(h, na.rm = TRUE) == 0) return(NA)
  
  order <- order(ses)
  h_sorted <- h[order]
  
  mu <- mean(h_sorted, na.rm = TRUE)
  i <- 1:n
  R_i <- (i - 0.5) / n
  sum_h_R <- sum(h_sorted * R_i, na.rm = TRUE)
  
  CI <- (2 / (mu * n)) * sum_h_R - 1
  return(CI)
}

# 自定义函数：绘制美化后的集中曲线（无网格、带边框和对角线）
plot_concentration_curve <- function(health_values, ses_values, output_pdf = NULL) {
  h <- as.numeric(health_values)
  ses <- as.numeric(ses_values)
  
  order <- order(ses)
  h_sorted <- h[order]
  
  n <- length(h)
  cum_h <- cumsum(h_sorted)
  total_h <- sum(h_sorted)
  
  X <- (1:n) / n
  Y <- cum_h / total_h
  
  df_plot <- data.frame(X = X, Y = Y)
  
  ci <- concentration_index(h, ses)
  ci_label <- sprintf("Concentration Index = %.4f", ci)
  
  p <- ggplot(df_plot, aes(x = X, y = Y)) +
    geom_area(fill = "#a6cee3", alpha = 0.6) +   # 阴影区域
    geom_line(color = "#1f78b4", size = 1.5) +   # 集中曲线
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50", size = 1) +  # 对角线
    # 四条边框线
    geom_segment(aes(x = 0, y = 0, xend = 1, yend = 0), color = "black", size = 1) +  # 下边框
    geom_segment(aes(x = 1, y = 0, xend = 1, yend = 1), color = "black", size = 1) +  # 右边框
    geom_segment(aes(x = 1, y = 1, xend = 0, yend = 1), color = "black", size = 1) +  # 上边框
    geom_segment(aes(x = 0, y = 1, xend = 0, yend = 0), color = "black", size = 1) +  # 左边框
    annotate("text", x = 0.05, y = 0.85, label = ci_label, size = 5, hjust = 0, fontface = "italic") +
    labs(
      title = "Concentration Curve",
      x = "Cumulative share of population (by SES)",
      y = "Cumulative share of LAI loss"
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      axis.title = element_text(face = "bold"),
      panel.grid = element_blank()  # 删除背景网格线
    ) +
    coord_fixed() +  # 保持1:1长宽比
    scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
    scale_y_continuous(limits = c(0, 1), expand = c(0, 0))
  
  if (!is.null(output_pdf)) {
    ggsave(output_pdf, p, width = 7, height = 7)
    cat("集中曲线已保存为：", output_pdf, "\n")
  }
  
  print(p)
}

# 主程

df <- read_excel("D:/37_Phd_thesis/0_Chapter2/3.5.3/lorenz.xlsx",
                 sheet = "kNDVI")
# 替换为你实际的列名
gdp_col <- "GDP_perperson"
hhe_col <- "Dominant_social_pro"

ses_values <- df[[gdp_col]]
health_values <- df[[hhe_col]]

# 计算集中指数
ci <- concentration_index(health_values, ses_values)
cat(sprintf("集中指数 (Concentration Index): %.4f\n", ci))

plot_concentration_curve(health_values, ses_values)