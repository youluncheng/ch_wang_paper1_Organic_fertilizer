library(tidyverse)
library(scales)
library(grid)
library(cowplot)
suppressPackageStartupMessages({ library(ggtext) })

df <- data.frame(
  Benefits = c(rep("EB", 8), rep("HB", 7), rep("CB", 3)),
  Nr = c("NOx","NH₃","NOx","NH₃","NOx","NO₃⁻","N₂O","NOx","NH₃","NOx","NH₃","NOx","NO₃⁻","N₂O","NO₃⁻","NOx","NH₃","N₂O"),
  EF = c("ADB-NOx","PBN-NH₃","OEF-NOx","PDB-NH₃","PBN-NOx","NP-NO₃⁻","OUC-N₂O","OEC-NOx","IRD-NH₃","RV-NOx","RV-NH₃","IRD-NOx","NOT-NO₃⁻","OUH-N₂O","RCC-NO₃⁻","PM/CS-NOx","PM/CS-NH₃","GGE-N₂O"),
  SYN = c(0.09, 94.71, 0.84, 1.1,7.34, 6.80,1.84,1.43,60.4, 0.29, 3.8,21.92,1.76,1.84,22.17,11.00,47.29,18.66),
  OF = c(0.05, 52.69, 0.46,0.61, 4.00, 2.47,0.23, 0.78,33.6,0.16, 2.11,11.96, 0.64,0.23,8.05,6.00,26.31,2.33),
  OPSR = c(0.07, 79.75, 0.71,0.93, 6.15, 5.26,1.26,1.2,50.86,0.25,3.2,18.38,1.36,1.26,17.14,9.22,39.82,12.85),
  ID = c("ADB","PBN","OEF","PDB","PBN","NP","OUC","OEC","IRD","RV","RV","IRD","NOT","OUH","RCC","PM/CS","PM/CS","GGE"),
  stringsAsFactors = FALSE
)

df_long <- df %>%
  pivot_longer(cols = c(OF, OPSR, SYN), names_to = "Indicator", values_to = "Value") %>%
  mutate(
    Benefits = factor(Benefits, levels = c("EB","HB","CB")),
    Nr = factor(Nr, levels = c("NOx","NH₃","NO₃⁻","N₂O")),
    Indicator = factor(Indicator, levels = c("OF","OPSR","SYN")),
    Nr_Indicator = interaction(Nr, Indicator, sep = "_"),
    group_id = as.integer(factor(Nr_Indicator)),
    triad_group = rep(1:(n()/3), each = 3),
    row_type = "data",
    Value_trunc = Value 
  )

gap_blank_rows <- 1.5
blank_block <- tibble(
  Benefits = NA_character_, Nr = factor(NA, levels = levels(df_long$Nr)), EF = NA_character_, Indicator = factor("OF", levels = levels(df_long$Indicator)), Value = NA_real_, Value_trunc = NA_real_, Nr_Indicator = factor(NA, levels = levels(df_long$Nr_Indicator)), ID = NA_character_, group_id = NA_integer_, triad_group = NA_integer_, row_type = "blank"
)

add_blank <- function(df_sub, n_blank) {
  bind_rows(df_sub, bind_rows(rep(list(blank_block), n_blank)))
}

df_aug <- bind_rows(
  add_blank(df_long %>% filter(Benefits == "EB"), gap_blank_rows),
  add_blank(df_long %>% filter(Benefits == "HB"), gap_blank_rows),
  add_blank(df_long %>% filter(Benefits == "CB"), gap_blank_rows)
)

df_final <- df_aug %>%
  mutate(x_circle = seq_len(nrow(.)), circle_sector = Benefits, value = Value_trunc)

max_x <- max(df_final$x_circle, na.rm = TRUE)
max_value_trunc <- max(df_final$value, na.rm = TRUE)  
max_value_original <- max(df_long$Value, na.rm = TRUE) 

df_labels <- df_final %>%
  filter(row_type == "data") %>%
  mutate(
    theta = (x_circle / max_x) * 2 * pi,
    angle_deg = theta * 180/pi,
    text_angle = 90 - angle_deg,
    text_angle = ifelse(text_angle < -90, text_angle + 180,
                        ifelse(text_angle > 90, text_angle - 180, text_angle)),
    y_label = value + max_value_trunc * 0.18,
    label_text = case_when(
      Benefits == "CB" & ID == "PM/CS" & Nr == "NOx" & Indicator == "OF" ~ "-6.00",
      Benefits == "CB" & ID == "PM/CS" & Nr == "NOx" & Indicator == "OPSR" ~ "-9.22",
      Benefits == "CB" & ID == "PM/CS" & Nr == "NOx" & Indicator == "SYN" ~ "-11.00",
      Benefits == "CB" & ID == "PM/CS" & Nr == "NH₃" & Indicator == "OF" ~ "-26.31",
      Benefits == "CB" & ID == "PM/CS" & Nr == "NH₃" & Indicator == "OPSR" ~ "-39.82",
      Benefits == "CB" & ID == "PM/CS" & Nr == "NH₃" & Indicator == "SYN" ~ "-47.29",
      TRUE ~ round(Value, 2) %>% as.character()
    )
  )

group_centers <- df_final %>%
  filter(row_type == "data") %>%
  group_by(Benefits) %>%
  summarise(x_center = mean(x_circle), .groups = "drop") %>%
  mutate(theta = x_center / max_x * 2*pi,
         label = Benefits,
         y = max_value_trunc * 1.45)

use_geomtextpath <- FALSE
if (requireNamespace("geomtextpath", quietly = TRUE)) {
  try({
    library(geomtextpath)
    use_geomtextpath <- TRUE
  }, silent = TRUE)
}

data_positions <- df_final %>%
  filter(row_type == "data") %>%
  mutate(data_idx = row_number(),
         triad_idx = ceiling(data_idx / 3))

label_data_centers <- data_positions %>%
  group_by(triad_idx) %>%
  summarise(x_center = mean(x_circle, na.rm = TRUE),
            ID = first(ID),
            .groups = "drop") %>%
  mutate(
    x_prop = x_center / max(df_final$x_circle, na.rm = TRUE),
    theta_center = x_prop * 2 * pi
  ) %>%
  arrange(theta_center)

arc_radius_factor <- 0.4
arc_span_default <- 0.55
eps_spacing <- 0.06
arc_radius <- -max_value_trunc * 0.30 * arc_radius_factor 

thetas <- label_data_centers$theta_center
n_groups <- length(thetas)

theta_prev <- dplyr::lag(thetas, default = thetas[n_groups] - 2*pi)
midpoint_prev <- (theta_prev + thetas) / 2
midpoint_next <- (thetas + dplyr::lead(thetas, default = thetas[1] + 2*pi)) / 2

label_data_centers <- label_data_centers %>%
  mutate(
    midpoint_prev = midpoint_prev,
    midpoint_next = midpoint_next,
    theta_start_lim = midpoint_prev + eps_spacing/2,
    theta_end_lim = midpoint_next - eps_spacing/2,
    theta_start_pref = theta_center - arc_span_default/2,
    theta_end_pref = theta_center + arc_span_default/2,
    theta_start = pmax(theta_start_pref, theta_start_lim),
    theta_end = pmin(theta_end_pref, theta_end_lim)
  ) %>%
  mutate(
    theta_mid = (theta_start + theta_end)/2,
    theta_start = ifelse(theta_start <= theta_end, theta_start, theta_mid - 0.02),
    theta_end = ifelse(theta_start <= theta_end, theta_end, theta_mid + 0.02)
  )

if (use_geomtextpath) {
  arc_data <- label_data_centers %>%
    rowwise() %>%
    do({
      tibble(
        ID = .$ID,
        triad_group = .$triad_idx,
        theta = seq(.$theta_start, .$theta_end, length.out = 120),
        r = arc_radius
      )
    }) %>%
    ungroup() %>%
    mutate(x_plot = theta / (2*pi) * max_x,
           y_plot = r)
  
  arc_layer <- geom_textpath(
    data = arc_data,
    aes(x = x_plot, y = y_plot, label = ID, group = triad_group),
    size = 6,
    fontface = "bold",
    upright = TRUE,
    linewidth = 0,
    text_smoothing = 0,
    color = "black",
    family = "Arial"
  )
} else {
  char_arc_builder2 <- function(theta_start, theta_end, r, label) {
    chars <- strsplit(as.character(label), "")[[1]]
    n <- length(chars)
    theta_seq <- if (n==1) mean(c(theta_start, theta_end))
    else seq(theta_start, theta_end, length.out = n)
    tibble(char = chars, theta = theta_seq, r = r)
  }
  
  arc_data <- label_data_centers %>%
    rowwise() %>%
    do({
      lab <- .
      char_arc_builder2(lab$theta_start, lab$theta_end, arc_radius, lab$ID) %>%
        mutate(ID = lab$ID, triad_group = lab$triad_idx)
    }) %>%
    ungroup() %>%
    mutate(
      x_plot = theta / (2*pi) * max_x,
      y_plot = r,
      angle_deg = (theta*180/pi + 90) %% 360,
      angle_plot = ifelse(angle_deg>180, angle_deg-180, angle_deg),
      hjust = ifelse(angle_deg > 90 & angle_deg < 270, 1, 0)
    )
  
  arc_layer <- geom_text(
    data = arc_data,
    aes(x = x_plot, y = y_plot, label = char,
        angle = angle_plot, hjust = hjust),
    size = 3.2,
    fontface = "bold",
    color = "black",
    family = "Arial"
  )
}

radial_breaks <- seq(0, 100, by = 20)
radial_labels_text <- as.character(radial_breaks)

radial_labels <- tibble(
  y = radial_breaks,
  label = radial_labels_text
)

ylim_min <- -max_value_trunc * 1.3
radial_title_text <- "US$ billion yr⁻¹"

p_main <- ggplot(df_final, aes(x = x_circle, y = value)) +
  geom_col(aes(y = max_value_trunc * 1.3,
               fill = ifelse(circle_sector %in% c("EB","HB","CB"),
                             "#D9EAED", "white")),
           width = 1, alpha = 0.5, na.rm = TRUE) +
  geom_col(data = filter(df_final, row_type == "data"),
           aes(fill = Nr_Indicator),
           width = 0.98,
           position = position_dodge2(width = 0.98, preserve = "single"),
           na.rm = TRUE) +
  geom_text(data = radial_labels,
            aes(x = 0, y = y, label = label),
            inherit.aes = FALSE,
            size = 8,
            fontface = "bold",
            family = "Arial") +
  annotate("text", x = 0, y = 60,
           label = radial_title_text,
           angle = 95,
           size = 7,
           fontface = "bold",
           family = "Arial") +
  annotate("text", x = 0, y = ylim_min,
           label = "External cost",
           size = 14,
           fontface = "bold",
           family = "Arial") +
  geom_text(data = df_labels,
            aes(x = x_circle, y = y_label,
                label = label_text, angle = text_angle),
            size = 6,
            family = "Arial") +
  arc_layer +
  geom_text(data = group_centers,
            aes(x = x_center, y = y, label = label),
            size = 12,
            fontface = "bold",
            family = "Arial") +
  coord_polar(start = 0, direction = 1, clip = "off") +
  scale_x_continuous(expand = c(0,0),
                     limits = c(0, max_x + 1)) +
  scale_y_continuous(breaks = radial_breaks,
                     limits = c(ylim_min, max_value_trunc * 1.5)) +
  scale_fill_manual(
    values = c(
      "NOx_OF" = "#a6cee3","NOx_OPSR" = "#fdbf6f","NOx_SYN" = "#DE978F",
      "NH₃_OF" = "#1a4b79","NH₃_OPSR" = "#DCAA2E","NH₃_SYN" = "#945F59",
      "NO₃⁻_OF" = "#1f78b4","NO₃⁻_OPSR" = "#D0D154","NO₃⁻_SYN" = "#A74539",
      "N₂O_OF" = "#4b7a81","N₂O_OPSR" = "#ffedcb","N₂O_SYN" = "#A31A09",
      "#D9EAED" = "#D9EAED","white" = "white"
    ),
    na.translate = FALSE
  ) +
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    plot.margin = margin(-2.2, -2.2, -2.2, -2.2, "cm"),
    legend.position = "none",
    plot.background = element_rect(fill = NA, color = NA),
    panel.background = element_rect(fill = NA, color = NA),
    text = element_text(family = "Arial")
  )

ggsave(
  filename = "D:/BaiduNetdiskDownload/paper1/fig4/b/benifit.png",
  plot = p_main,
  width = 12,
  height = 12,
  dpi = 300,
  bg = "transparent"
)



















library(tidyverse)
library(scales)
library(grid)
library(cowplot)
suppressPackageStartupMessages({ library(ggtext) })

legend_source_plot <- ggplot(filter(df_final, row_type == "data"), 
                             aes(x=x_circle, y=value, fill=Nr_Indicator)) +
  geom_col() +
  scale_fill_manual(
    values = c("NOx_OF" = "#a6cee3", "NOx_OPSR" = "#fdbf6f", "NOx_SYN" = "#DE978F",
               "NH₃_OF" = "#1a4b79", "NH₃_OPSR" = "#DCAA2E", "NH₃_SYN" = "#945F59",
               "NO₃⁻_OF" = "#1f78b4", "NO₃⁻_OPSR" = "#D0D154", "NO₃⁻_SYN" = "#A74539",
               "N₂O_OF" = "#4b7a81", "N₂O_OPSR" = "#ffedcb", "N₂O_SYN" = "#A31A09"),
    breaks = c("NOx_OF","NOx_OPSR","NOx_SYN",
               "NH₃_OF","NH₃_OPSR","NH₃_SYN",
               "NO₃⁻_OF","NO₃⁻_OPSR","NO₃⁻_SYN",
               "N₂O_OF","N₂O_OPSR","N₂O_SYN"),
    guide = guide_legend(
      ncol = 1,
      title = NULL,
      keywidth = unit(0.8, "cm"),
      keyheight = unit(0.8, "cm")
    ),
    na.translate = FALSE 
  ) +
  theme_minimal() +
  theme(
    legend.position = "right",
    legend.background = element_rect(fill = "transparent", color = NA),
    legend.key = element_rect(fill = "transparent", color = NA),
    text = element_text(size = 12, color = "black", family = "Arial"),
    legend.margin = margin(0,0,0,0),
    legend.box.margin = margin(0,0,0,0),
    legend.spacing = unit(0, "pt"),
    legend.spacing.x = unit(0.2, "cm"),
    legend.spacing.y = unit(0.2, "cm")
  )

legend_grob_column <- get_legend(legend_source_plot)

legend_width_in  <- convertWidth(sum(legend_grob_column$widths), "in", valueOnly = TRUE)
legend_height_in <- convertHeight(sum(legend_grob_column$heights), "in", valueOnly = TRUE)

final_legend_plot <- ggdraw(legend_grob_column) +
  theme(plot.margin = margin(5, 15, 5, 5, "pt"))

ggsave(
  filename = "D:/BaiduNetdiskDownload/paper1/fig4/b/lenged.png",
  plot = final_legend_plot,
  width = legend_width_in + 0.5,
  height = legend_height_in + 0.2,
  dpi = 300,
  bg = "transparent"
)

library(ggplot2)
library(cowplot)
library(magick)

path_benifit <- "D:/BaiduNetdiskDownload/paper1/fig4/b/Benifit.png"
path_nr      <- "D:/BaiduNetdiskDownload/paper1/fig4/b/NR.png"
path_legend  <- "D:/BaiduNetdiskDownload/paper1/fig4/b/lenged.png"

plot_nr      <- ggdraw() + draw_image(path_nr, scale = 1.15)
plot_benifit <- ggdraw() + draw_image(path_benifit, scale = 1.15)
plot_legend  <- ggdraw() + draw_image(path_legend, valign = 0.5, halign = 0.5, scale = 0.95)

right_column <- plot_grid(
  plot_nr,
  plot_benifit,
  ncol = 1,
  rel_heights = c(1, 1)
)

final_combined_plot <- plot_grid(
  plot_legend,
  right_column,
  ncol = 2,
  rel_widths = c(1.5, 4),
  labels = "",
  label_size = 12,
  label_fontfamily = "Arial",
  label_x = 0.02,
  label_y = 0.98
)

final_with_margin <- ggdraw(final_combined_plot) + 
  theme(
    plot.margin = margin(t = 0.9, r = 0.3, b = 0.3, l = 0.3, unit = "cm"),
    text = element_text(family = "Arial")
  )

output_path <- "D:/BaiduNetdiskDownload/paper1/fig4/b/b.png"

target_width <- 8 
target_height <- target_width * (60/40)

ggsave(
  filename = output_path,
  plot = final_with_margin,
  width = target_width,
  height = target_height,
  units = "cm",
  dpi = 300,
  bg = "white"
)

cat("Image saved\n")
cat(sprintf("Size: %.1f cm x %.1f cm\n", target_width, target_height))
cat("Path:", output_path)

library(magick)

path_a <- "D:/BaiduNetdiskDownload/paper1/fig4/a/a.png"
path_b <- "D:/BaiduNetdiskDownload/paper1/fig4/b/b.png"
output_path <- "D:/BaiduNetdiskDownload/paper1/fig4/b/ab.png"

if(!file.exists(path_a)) stop(paste("File not found:", path_a))
if(!file.exists(path_b)) stop(paste("File not found:", path_b))

img_a <- image_read(path_a)
img_b <- image_read(path_b)

img_a_resized <- image_resize(img_a, "1181x")
img_b_resized <- image_resize(img_b, "944x")

img_a_labeled <- image_annotate(img_a_resized, "a",
                                size = 60,
                                font = "Arial",
                                weight = 700,
                                color = "black",
                                gravity = "northwest",
                                location = "+20+10")

img_b_labeled <- image_annotate(img_b_resized, "b",
                                size = 60,
                                font = "Arial",
                                weight = 700,
                                color = "black",
                                gravity = "northwest",
                                location = "+20+10")

img_combined_raw <- image_append(c(img_a_labeled, img_b_labeled), stack = FALSE)

img_filled <- image_background(img_combined_raw, "white")

target_width_px <- round(18 / 2.54 * 300)

img_final <- image_resize(img_filled, paste0(target_width_px, "x"))

image_write(img_final, path = output_path, density = "600x600")

message("Done")