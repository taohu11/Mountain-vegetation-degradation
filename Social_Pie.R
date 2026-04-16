library(readxl)
library(ggplot2)
library(gridExtra)

df <- read_excel("D:/37_Phd_thesis/0_Chapter2/Social_ecological_vegetation_related/Social.xlsx",
                 sheet = "Graze_expansion")

# 🔥 新的列名
cols <- c("weituihua_proportion",
          "degradation_proportion")

# ---------- 第 1 行 ----------
df1 <- data.frame(
  Category = c("Weituihua", "Degradation"),
  Value = as.numeric(df[1, cols])
)

p1 <- ggplot(df1, aes(x = "", y = Value, fill = Category)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  scale_fill_manual(values = c("Weituihua" = "#ccd5ae",
                               "Degradation" = "#006d77")) +
  theme_void() +
  labs(title = "kNDVI: Change Proportion")

# ---------- 第 2 行 ----------
df2 <- data.frame(
  Category = c("Weituihua", "Degradation"),
  Value = as.numeric(df[2, cols])
)

p2 <- ggplot(df2, aes(x = "", y = Value, fill = Category)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  scale_fill_manual(values = c("Weituihua" = "#ccd5ae",
                               "Degradation" = "#006d77")) +
  theme_void() +
  labs(title = "LAI: Change Proportion")

# 并排显示
grid.arrange(p1, p2, nrow = 1)
