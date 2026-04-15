# ======================================================
# Figure: Vertical Forest Plot (Academic, PT-based)
# ======================================================

rm(list = ls())

library(data.table)
library(ggplot2)
library(readxl)
library(dplyr)
library(stringr)

to_mm <- 25.4 / 72.27 

font_family <- "sans"

font_axis_title <- 10
font_axis_text  <- 10
font_star       <- 16

size_point      <- 15
size_stroke     <- 5
size_line_thin  <- 4
size_line_thick <- 8
size_vline      <- 3
size_tick       <- 2
size_border     <- 2

file_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/回归结果.xlsx"
if (!file.exists(file_path)) stop("")

data <- as.data.table(read_excel(file_path))

data <- data[!Variable %in% c("QE", "df", "pval.QE", "I2", "intrcpt") &
               !is.na(Estimate)]

setnames(
  data,
  old = c("Variable", "Estimate", "SE", "Pval",
          "CI95.lb", "CI95.ub", "CI99.lb", "CI99.ub"),
  new = c("Moderator", "Parameter_estimate", "Standard_error", "p_value",
          "CI95_low", "CI95_high", "CI99_low", "CI99_high")
)

data$significance <- ifelse(
  data$p_value < 0.001, "***",
  ifelse(data$p_value < 0.01, "**",
         ifelse(data$p_value < 0.05, "*", ""))
)

data$significance_pos <- ifelse(
  data$Parameter_estimate >= 0,
  data$CI99_high,
  data$CI99_low
)

data[, Moderator := gsub("yes$", "", Moderator)]
data[, Moderator := gsub("no$", "_no", Moderator)]
data[, Moderator := gsub("_scaled", "", Moderator)]
data[, Moderator := gsub("crop_type", "", Moderator)]
data[, Moderator := gsub(":", "_", Moderator)]

data[, Moderator := dplyr::recode(
  Moderator,
  "n_dose" = "N Dose",
  "rice" = "Rice",
  "wheat" = "Wheat",
  "clay" = "Clay",
  "soc" = "SOC",
  "ph" = "pH",
  "mat" = "MAT",
  "map" = "MAP",
  "CFN_60_100" = "CFN 60–100",
  "CFN_30_60"  = "CFN 30–60",
  "CFN_0_30"   = "CFN 0–30"
)]

data$Moderator <- factor(data$Moderator, levels = rev(unique(data$Moderator)))

my_colors <- c(
  "#736B78", "#9888A2", "#B1A8B5", "#BEAACA", "#D1C3D9", "#EAE0EE",
  "#6F7F87", "#95ACB7", "#94BDD0", "#9B606A", "#976870", "#B18E94",
  "#DEB2B9", "#DAC7CA", "#47594A", "#739178", "#92B197", "#C8E5CD"
)

p1 <- ggplot(
  data,
  aes(y = Moderator,
      x = Parameter_estimate,
      fill = Moderator,
      color = Moderator)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "gray40",
    size = size_vline * to_mm
  ) +
  geom_errorbar(
    aes(xmin = CI99_low, xmax = CI99_high),
    width = 0,
    size = size_line_thin * to_mm,
    alpha = 0.6
  ) +
  geom_errorbar(
    aes(xmin = CI95_low, xmax = CI95_high),
    width = 0,
    size = size_line_thick * to_mm
  ) +
  geom_point(
    shape = 21,
    color = "white",
    size = size_point * to_mm,
    stroke = size_stroke * to_mm
  ) +
  geom_text(
    aes(x = significance_pos, label = significance),
    family = font_family,
    size = font_star * to_mm,
    hjust = ifelse(data$Parameter_estimate >= 0, -0.4, 1.4),
    vjust = 0.6,
    color = "black"
  ) +
  theme_minimal(base_family = font_family) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "gray90", size = 0.5 * to_mm),
    panel.grid.minor = element_blank(),
    legend.position = "none",
    axis.title.y = element_blank(),
    axis.text.y  = element_text(size = font_axis_text, face = "bold"),
    axis.text.x  = element_text(size = font_axis_text),
    axis.title.x = element_text(size = font_axis_title, face = "bold"),
    axis.ticks = element_line(size = size_tick * to_mm),
    axis.line.x = element_line(size = size_border * to_mm),
    panel.border = element_rect(
      color = "black",
      fill = NA,
      size = size_border * to_mm
    )
  ) +
  scale_fill_manual(values = my_colors) +
  scale_color_manual(values = my_colors) +
  labs(x = "Parameter estimate (Yield)")

print(p1)

out_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/Figure_Regression.png"

ggsave(
  filename = out_path,
  plot = p1,
  width = 18,
  height = 20,
  units = "cm",
  dpi = 300
)