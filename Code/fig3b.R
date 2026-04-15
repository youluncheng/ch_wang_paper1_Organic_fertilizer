rm(list = ls())
library(tidyverse)
library(data.table)
library(readxl)
library(FactoMineR)
library(ggplot2)

df <- read_xlsx("D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx", sheet = 5)
df <- as.data.table(df)

positive_vars <- c(
  "SOC","TN","AP","AK","MWD","NH4N","NO3N","MBC","MBN",
  "Urea","Dehydrogenase","Acidphosphatase","Alkalinephosphatase",
  "Catalase","βglucosidase","ShannonBacteria","ShannonFungi"
)
negative_vars <- c("BD","pH","CN")

all_var_names <- c(
  paste0(positive_vars, "_Control"),
  paste0(positive_vars, "_Treat"),
  paste0(negative_vars, "_Control"),
  paste0(negative_vars, "_Treat")
)
valid_cols <- intersect(all_var_names, colnames(df))

long_df <- df %>%
  pivot_longer(
    cols = all_of(valid_cols),
    names_to = c("Indicator", "Group"),
    names_sep = "_",
    values_to = "Value"
  ) %>%
  drop_na(Value) %>%
  mutate(SampleID = row_number()) %>%
  select(SampleID, management, duration, n_dose, crop_type, OF_type, Indicator, Group, Value)

long_df <- long_df %>%
  group_by(Indicator) %>%
  mutate(Z = scale(Value)[,1]) %>%
  ungroup()

positive_score <- function(z, a=3) 1/(1+exp(-a*z))
negative_score <- function(z, a=3) 1/(1+exp(a*z))

long_df <- long_df %>%
  mutate(
    Score = case_when(
      Indicator %in% positive_vars ~ positive_score(Z),
      Indicator %in% negative_vars ~ negative_score(Z),
      TRUE ~ NA_real_
    )
  )

score_wide <- long_df %>%
  group_by(SampleID, management, duration, n_dose, crop_type, OF_type, Group, Indicator) %>%
  summarise(Score = mean(Score, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = Indicator, values_from = Score)

numeric_data <- score_wide %>% select(where(is.numeric))

if (ncol(numeric_data) == 1) {
  SHI <- numeric_data[[1]]
} else {
  pca_result <- PCA(numeric_data, graph = FALSE)
  eigenvalues <- pca_result$eig
  variance_explained <- eigenvalues[,2]/100
  cumulative_explained <- eigenvalues[,3]/100
  selected_pcs <- which(cumulative_explained <= 0.8)
  if(length(selected_pcs) == 0) selected_pcs <- 1
  dim_names <- paste0("Dim.", selected_pcs)
  dim_names <- dim_names[dim_names %in% colnames(pca_result$ind$coord)]
  weights <- variance_explained[as.numeric(gsub("Dim\\.","",dim_names))]
  weights <- weights / sum(weights)
  scores_matrix <- pca_result$ind$coord[,dim_names,drop=FALSE]
  SHI_raw <- as.vector(as.matrix(scores_matrix) %*% weights)
  SHI <- (SHI_raw - min(SHI_raw)) / (max(SHI_raw) - min(SHI_raw))
}

score_wide$SHI <- SHI

score_wide <- score_wide %>%
  filter(!is.na(n_dose)) %>%
  mutate(
    Duration = case_when(
      duration < 3 ~ "<3",
      duration >= 3 & duration <= 10 ~ "3-10",
      duration > 10 ~ ">10"
    ),
    n_dose = case_when(
      n_dose < 100 ~ "<100",
      n_dose >= 100 & n_dose <= 200 ~ "100-200",
      n_dose > 200 ~ ">200"
    )
  )

result_combined <- score_wide %>%
  pivot_longer(
    cols = c(management, Duration, n_dose, crop_type, OF_type),
    names_to = "Facet",
    values_to = "GroupLevel"
  ) %>%
  filter(!is.na(GroupLevel)) %>%
  group_by(Facet, GroupLevel, Group) %>%
  summarise(
    SHI_mean = mean(SHI, na.rm=TRUE),
    SHI_sd = sd(SHI, na.rm=TRUE),
    n = n(),
    SHI_se = SHI_sd/sqrt(n),
    .groups="drop"
  ) %>%
  arrange(Facet, GroupLevel) %>%
  mutate(GroupLevel_f = factor(GroupLevel, levels = unique(GroupLevel)),
         y_pos = as.numeric(GroupLevel_f))

management_levels <- c("CF", "CFN_0-30", "CFN_30-60", "CFN_60-100", "OF")
management_labels <- c("CF", "CFN 0-30", "CFN 30-60", "CFN 60-100", "OF")

OF_type_levels   <- c("Manure", "Compost", "Green manure")
duration_levels  <- c("<3", "3-10", ">10")
n_dose_levels    <- c("<100", "100-200", ">200")
crop_type_levels <- c("maize", "wheat", "rice")

facet_levels <- c("management", "OF_type", "Duration", "n_dose", "crop_type")

result_combined <- result_combined %>%
  mutate(
    Facet = factor(Facet, levels = facet_levels),
    GroupLevel_f = case_when(
      Facet == "management" ~ factor(GroupLevel, levels = management_levels),
      Facet == "OF_type" ~ factor(GroupLevel, levels = OF_type_levels),
      Facet == "Duration" ~ factor(GroupLevel, levels = duration_levels),
      Facet == "n_dose" ~ factor(GroupLevel, levels = n_dose_levels),
      Facet == "crop_type" ~ factor(GroupLevel, levels = crop_type_levels),
      TRUE ~ factor(GroupLevel)
    )
  )

plot_data_clean <- result_combined %>%
  filter(!is.na(GroupLevel_f)) %>%
  mutate(GroupLevel_f = factor(GroupLevel_f)) 

dodge_width <- 0.8

facet_bg <- plot_data_clean %>%
  group_by(Facet) %>%
  summarise(
    xmin = min(as.numeric(GroupLevel_f)),
    xmax = max(as.numeric(GroupLevel_f)),
    .groups = "drop"
  ) %>%
  mutate(
    ymin = -Inf,
    ymax = Inf,
    fill_col = rep(c("#3D6A90", "#D4BC79"), length.out = n())
  )

facet_label_map <- c(
  management = "Management",
  OF_type    = "OF type",
  Duration   = "Duration",
  n_dose     = "N dose",
  crop_type  = "Crop type"
)

y_max <- max(plot_data_clean$SHI_mean, na.rm = TRUE)

combined_plot <- ggplot(plot_data_clean, aes(x = GroupLevel_f, y = SHI_mean, color = Group)) +
  geom_rect(
    data = facet_bg,
    aes(xmin = xmin - 0.5, xmax = xmax + 0.5, ymin = ymin, ymax = ymax, fill = fill_col),
    inherit.aes = FALSE,
    alpha = 0.25
  ) +
  geom_linerange(
    aes(ymin = 0, ymax = SHI_mean),
    position = position_dodge(width = dodge_width),
    linewidth = 0.8, na.rm = TRUE
  ) +
  geom_point(
    position = position_dodge(width = dodge_width),
    size = 3, na.rm = TRUE
  ) +
  geom_errorbar(
    aes(ymin = SHI_mean - SHI_se, ymax = SHI_se + SHI_mean),
    position = position_dodge(width = dodge_width),
    width = 0.4, linewidth = 0.6, na.rm = TRUE
  ) +
  geom_text(
    data = facet_bg,
    aes(
      x = (xmin + xmax)/2,
      y = y_max * 1.05,
      label = facet_label_map[Facet]
    ),
    fontface = "bold",
    size = 3.5, 
    vjust = 0,
    inherit.aes = FALSE
  ) +
  labs(
    title = "Soil health index of different groups",
    x = NULL,
    y = NULL
  ) +
  scale_color_manual(values = c("Treat" = "#2D5374", "Control" = "#E9E496")) +
  scale_fill_identity() +
  scale_y_continuous(labels = function(x) sprintf("%.2f", x)) +
  coord_cartesian(ylim = c(0.2, 0.3)) +
  scale_x_discrete(labels = function(x) {
    recode(x,
           "CF" = "CF",
           "CFN_0-30" = "CFN 0-30",
           "CFN_30-60" = "CFN 30-60",
           "CFN_60-100" = "CFN 60-100",
           "OF" = "OF",
           "maize" = "Maize",
           "wheat" = "Wheat",
           "rice" = "Rice")
  }) +
  theme_minimal(base_size = 10) +
  theme(
    axis.text.x = element_text(
      angle = 45, hjust = 1, size = 8, face = "bold",
      color = "black", family = "Arial"
    ),
    axis.text.y = element_text(
      size = 8, face = "bold", color = "black", family = "Arial"
    ),
    legend.title = element_blank(),
    legend.text = element_text(size = 8, family = "Arial"),
    legend.key.size = unit(0.4, "cm"),
    legend.position = c(1, 1.1),
    legend.direction = "horizontal",
    legend.justification = c("right", "top"),
    legend.background = element_rect(fill = NA, color = NA),
    plot.margin = ggplot2::margin(t = 0, r = 0, b = 0, l = 0),
    plot.title = element_text(
      hjust = 0.5, vjust = 1, size = 13, face = "bold",
      color = "black", family = "Arial"
    ),
    plot.title.position = "panel"
  )

save_path <- "D:/BaiduNetdiskDownload/paper1/fig3/SHI.png"

ggsave(
  filename = save_path,
  plot = combined_plot,
  width = 18,
  height = 7,
  units = "cm",
  dpi = 300
)





library(magick)

rm(list = ls())

img1_path <- "D:/BaiduNetdiskDownload/paper1/fig3/Meta analysis of soil indicators.png"
img2_path <- "D:/BaiduNetdiskDownload/paper1/fig3/SHI.png" 

target_width_cm <- 18
target_dpi <- 300
target_width_px <- round(target_width_cm / 2.54 * target_dpi)

img1 <- image_read(img1_path)
img2 <- image_read(img2_path)

info1 <- image_info(img1)
info2 <- image_info(img2)

max_pixel_width <- max(info1$width, info2$width)

center_image <- function(img, target_w) {
  info <- image_info(img)
  if (info$width < target_w) {
    border_w <- (target_w - info$width) / 2
    img <- image_border(img, "white", geometry = paste0(border_w, "x0"))
    img <- image_crop(img, geometry = paste0(target_w, "x", info$height), gravity = "Center")
  }
  return(img)
}

img1_norm <- center_image(img1, max_pixel_width)
img2_norm <- center_image(img2, max_pixel_width)

scale_factor <- max_pixel_width / target_width_px
target_pt <- 14
font_size_px <- target_pt * (target_dpi / 72) * scale_factor

img1_labeled <- image_annotate(
  img1_norm, "a", 
  size = font_size_px, weight = 700, 
  location = "+20+20", color = "black", font = "Arial"
)

img2_labeled <- image_annotate(
  img2_norm, "b", 
  size = font_size_px, weight = 700, 
  location = "+20+20", color = "black", font = "Arial"
)

combined_img <- image_append(c(img1_labeled, img2_labeled), stack = TRUE)

final_img <- image_resize(combined_img, geometry = paste0(target_width_px, "x"))

output_path <- "D:/BaiduNetdiskDownload/paper1/fig3/总_18cm_AutoHeight.png"

image_write(final_img, path = output_path, format = "png", density = target_dpi)

final_info <- image_info(final_img)
final_height_cm <- final_info$height / target_dpi * 2.54

message("Done")