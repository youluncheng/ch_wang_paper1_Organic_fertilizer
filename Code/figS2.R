# ---------------------------------------------------------
# 1. 必要库
# ---------------------------------------------------------
library(readxl)
library(dplyr)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(ggplot2)
library(tidyr)

sf::sf_use_s2(FALSE)

# ---------------------------------------------------------
# 2. 读取数据
# ---------------------------------------------------------
df <- read_excel(
  "D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx",
  sheet = 3
)

if(!all(c("lon","lat","management") %in% names(df))) {
  stop("Missing required columns: lon, lat, management")
}

# ---------------------------------------------------------
# 3. 转为 sf 点
# ---------------------------------------------------------
df_sf <- st_as_sf(df, coords = c("lon", "lat"), crs = 4326, remove = FALSE)

# ---------------------------------------------------------
# 4. 获取国家数据
# ---------------------------------------------------------
world <- ne_countries(scale = "large", returnclass = "sf")

# ---------------------------------------------------------
# 5. 空间连接
# ---------------------------------------------------------
df_with_continent <- st_join(df_sf, world[, c("continent")])

cat("Unmatched points (continent NA): ", sum(is.na(df_with_continent$continent)), "\n")

# ---------------------------------------------------------
# 6. 统计比例
# ---------------------------------------------------------
all_management <- c("OF", "CF", "CFN_60-100", "CFN_30-60", "CFN_0-30")

continent_management_ratio <- df_with_continent %>%
  st_drop_geometry() %>%
  group_by(continent, management) %>%
  summarise(n = n(), .groups = "drop") %>%
  complete(continent, management = all_management, fill = list(n = 0)) %>%
  group_by(continent) %>%
  mutate(
    ratio = round(n / sum(n), 4),
    management = factor(management, levels = all_management)
  ) %>%
  arrange(continent, management)

print(continent_management_ratio)

# ---------------------------------------------------------
# 7. NA points
# ---------------------------------------------------------
na_points <- df_with_continent %>%
  filter(is.na(continent)) %>%
  st_drop_geometry() %>%
  select(lon, lat, management)

print(na_points)

# ---------------------------------------------------------
# 8. Colors
# ---------------------------------------------------------
custom_colors <- c(
  "OF" = "#1a4b79",       
  "CF" = "#ffedcb",       
  "CFN_60-100" = "#00739d",
  "CFN_30-60" = "#A90606", 
  "CFN_0-30" = "#d95f02"  
)

# ---------------------------------------------------------
# 9. Donut plots per continent
# ---------------------------------------------------------
output_dir <- "D:/BaiduNetdiskDownload/paper1/附件图/研究大洲分布"
if(!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

continents <- unique(continent_management_ratio$continent)

legend_labels <- c(
  "OF" = "OF",       
  "CF" = "CF",       
  "CFN_60-100" = "CFN 60-100", 
  "CFN_30-60" = "CFN 30-60", 
  "CFN_0-30" = "CFN 0-30"
)

for (cont in continents) {
  
  df_plot <- continent_management_ratio %>%
    filter(continent == cont)
  
  total_n <- sum(df_plot$n)
  
  p <- ggplot(df_plot, aes(x = 2, y = ratio, fill = management)) +
    geom_bar(stat = "identity", width = 1, color = "white") +
    coord_polar(theta = "y") +
    theme_void() +
    theme(
      legend.position = "right",
      legend.title = element_text(family = "Times New Roman", face = "bold", size = 14),
      legend.text = element_text(family = "Times New Roman", face = "bold", size = 12),
      plot.title = element_text(hjust = 0.5, face = "bold", size = 28),
      plot.margin = margin(t = 40, r = 10, b = 10, l = 10)
    ) +
    labs(
      fill = "Management",
      title = cont
    ) +
    annotate("text", x = 0.5, y = 0.5, label = paste0("n = ", total_n), size = 10, fontface = "bold") +
    scale_fill_manual(values = custom_colors, labels = legend_labels, drop = FALSE) +
    xlim(0.5, 2.5)
  
  ggsave(
    filename = paste0(output_dir, "/", cont, "_management_donut.png"),
    plot = p,
    width = 8,
    height = 8,
    dpi = 600
  )
}

# ---------------------------------------------------------
# 10. Combine plots
# ---------------------------------------------------------
library(patchwork)

plot_list <- list()

for (cont in continents) {
  
  df_plot <- continent_management_ratio %>%
    filter(continent == cont)
  
  total_n <- sum(df_plot$n)
  
  p <- ggplot(df_plot, aes(x = 2, y = ratio, fill = management)) +
    geom_bar(stat = "identity", width = 1, color = "white") +
    coord_polar(theta = "y") +
    theme_void() +
    theme(
      legend.position = "right",
      legend.title = element_text(family = "Times New Roman", face = "bold", size = 14),
      legend.text = element_text(family = "Times New Roman", face = "bold", size = 12),
      plot.title = element_text(hjust = 0.5, face = "bold", size = 28),
      plot.margin = margin(t = 40, r = 10, b = 10, l = 10)
    ) +
    labs(
      fill = "Management",
      title = cont
    ) +
    annotate("text", x = 0.5, y = 0.5, label = paste0("n = ", total_n), size = 10, fontface = "bold") +
    scale_fill_manual(values = custom_colors, labels = legend_labels, drop = FALSE) +
    xlim(0.5, 2.5)
  
  plot_list[[cont]] <- p
}

combined_plot <- (plot_list[[1]] | plot_list[[2]]) / 
  (plot_list[[3]] | plot_list[[4]]) /
  (plot_list[[5]] | plot_list[[6]])

print(combined_plot)

ggsave(
  filename = paste0(output_dir, "/combined_continents.png"),
  plot = combined_plot,
  width = 12,
  height = 16,
  dpi = 300
)
