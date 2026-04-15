library(tidyverse)
library(data.table)
library(readxl)
library(ggplot2)
library(geomtextpath)
library(gtable)
library(grid)
library(patchwork)

file_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx"
df <- read_xlsx(file_path, sheet = 5) %>% as.data.table()

positive_vars <- c("SOC","TN","AP","AK","MWD","NH4N","NO3N","MBC","MBN",
                   "Urea","Dehydrogenase","Acidphosphatase","Alkalinephosphatase",
                   "Catalase","βglucosidase","ShannonBacteria","ShannonFungi")
negative_vars <- c("BD","pH","CN")

indicator_order <- c("SOC", "TN", "AP", "AK", "NH4N", "NO3N", "CN", "MWD", "BD", "pH", 
                     "Urea", "Dehydrogenase", "Acidphosphatase", "Alkalinephosphatase", 
                     "Catalase", "βglucosidase", "MBC", "MBN", "ShannonBacteria", "ShannonFungi")

final_labels_list <- c("SOC", "TN", "AP", "AK", "NHN", "NON", "C/N", "MWD", "BD", "pH", 
                       "URA", "DHA", "ACP", "ALP", "CAT", "BG", "MBC", "MBN", "S-B", "S-F")

long_df <- df %>%
  pivot_longer(
    cols = intersect(c(paste0(positive_vars, "_Control"), paste0(positive_vars, "_Treat"),
                       paste0(negative_vars, "_Control"), paste0(negative_vars, "_Treat")),
                     colnames(df)),
    names_to = c("Indicator", "Group"),
    names_sep = "_",
    values_to = "Value"
  ) %>%
  drop_na(Value)

positive_score <- function(z, a = 3) 1/(1+exp(-a*z))
negative_score <- function(z, a = 3) 1/(1+exp(a*z))

long_df <- long_df %>%
  group_by(Indicator) %>%
  mutate(Z = scale(Value)[,1]) %>%
  ungroup() %>%
  mutate(Score = case_when(
    Indicator %in% positive_vars ~ positive_score(Z),
    Indicator %in% negative_vars ~ negative_score(Z),
    TRUE ~ NA_real_
  ))

mgmt_order <- c("CF", "CFN_0-30", "CFN_30-60", "CFN_60-100", "OF", "Overall")

radar_data <- long_df %>%
  group_by(management, Group, Indicator) %>%
  summarise(mean_score = mean(Score, na.rm = TRUE), .groups = "drop")

overall_data <- radar_data %>%
  group_by(Group, Indicator) %>%
  summarise(mean_score = mean(mean_score, na.rm = TRUE), .groups = "drop") %>%
  mutate(management = "Overall")

closed_radar_data <- bind_rows(radar_data, overall_data) %>%
  mutate(
    management = factor(management, levels = mgmt_order),
    Group = factor(Group, levels = c("Control", "Treat")),
    Indicator = factor(Indicator, levels = indicator_order)
  ) %>%
  group_by(management, Group) %>%
  mutate(id = as.numeric(Indicator)) %>%
  arrange(id) %>%
  do(add_row(
    .,
    management = .[1,]$management,
    Group = .[1,]$Group,
    Indicator = .[1,]$Indicator,
    mean_score = .[1,]$mean_score,
    id = 21
  )) %>%
  ungroup()

label_colors <- colorRampPalette(
  c("#CC9273", "#8DA7B3", "#B59EB9", "#C6CB91", "#7FADAE")
)(20)

label_layer_data <- data.frame(
  id = 1:20,
  Indicator = factor(indicator_order, levels = indicator_order),
  label_text = final_labels_list
) %>%
  mutate(
    tile_height = 0.28,
    y_tile = 1.18,
    y_text = 1.18
  )

p_base <- ggplot(closed_radar_data, aes(x = id, y = mean_score)) +
  geom_tile(
    data = label_layer_data,
    aes(x = id, y = y_tile, fill = Indicator, height = tile_height),
    width = 1, color = "white", linewidth = 0.1, show.legend = FALSE
  ) +
  geom_polygon(
    aes(fill = Group, group = interaction(management, Group)),
    alpha = 0.2, color = NA, show.legend = FALSE
  ) +
  geom_path(
    aes(color = Group, group = interaction(management, Group)),
    linewidth = 0.8
  ) +
  geom_point(
    data = filter(closed_radar_data, id <= 20),
    aes(color = Group),
    size = 0.8
  ) +
  geom_textpath(
    data = label_layer_data,
    aes(x = id, y = y_text, label = label_text),
    size = 2.4,
    color = "white",
    fontface = "bold",
    vjust = 0.5
  ) +
  coord_curvedpolar(start = -pi/20, clip = "off") +
  scale_fill_manual(values = c(
    "Control" = "#C1A8D4",
    "Treat" = "#7BA4B4",
    setNames(label_colors, indicator_order)
  )) +
  scale_color_manual(values = c(
    "Control" = "#C1A8D4",
    "Treat" = "#7BA4B4"
  )) +
  scale_x_continuous(limits = c(0.5, 20.5), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 1.32), breaks = seq(0, 1, 0.25), labels = NULL, expand = c(0,0)) +
  guides(color = guide_legend(title = NULL)) +
  theme_minimal(base_family = "Arial") +
  theme(
    axis.title = element_blank(),
    axis.text = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(color = "grey94", linetype = "dashed"),
    panel.grid.major.y = element_line(color = "grey94"),
    strip.text = element_text(face = "bold", size = 11),
    legend.position = "bottom",
    legend.title = element_blank(),
    panel.spacing = unit(0.5, "cm"),
    plot.margin = margin(5, 5, 5, 5)
  )

mgmt_labs <- c(
  "CF"="CF",
  "CFN_0-30"="CFN 0-30",
  "CFN_30-60"="CFN 30-60",
  "CFN_60-100"="CFN 60-100",
  "OF"="OF",
  "Overall"="Overall"
)

p_faceted <- p_base + facet_wrap(~ management, ncol = 2,
                                 labeller = labeller(management = mgmt_labs))

gt <- ggplotGrob(p_faceted)

strip_indices <- grep("strip-t", gt$layout$name)
strip_layout <- gt$layout[strip_indices, ]
correct_order <- order(strip_layout$t, strip_layout$l)
final_strip_indices <- strip_indices[correct_order]

labels <- letters[1:length(mgmt_order)]

for (i in seq_along(final_strip_indices)) {
  idx <- final_strip_indices[i]
  gt <- gtable_add_grob(
    gt,
    grobs = textGrob(
      labels[i],
      x = unit(10, "pt"),
      y = unit(0.5, "npc"),
      just = c("left", "center"),
      gp = gpar(fontface = "bold", fontsize = 12, fontfamily = "Arial")
    ),
    t = gt$layout[idx, ]$t,
    l = gt$layout[idx, ]$l,
    b = gt$layout[idx, ]$b,
    r = gt$layout[idx, ]$r,
    name = paste0("abc-label-", i)
  )
}

p_final <- wrap_elements(gt) + theme(plot.margin = margin(0,0,0,0))

print(p_final)

save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/"
file_name <- "SF9.png"
full_output_path <- file.path(save_path, file_name)

ggsave(
  filename = full_output_path,
  plot = p_final,
  width = 18,
  height = 22,
  dpi = 300,
  units = "cm"
)

cat("")
