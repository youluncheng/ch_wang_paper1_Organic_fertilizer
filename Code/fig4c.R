library(ggplot2)
library(dplyr)
library(tidyr)
library(ggbreak)
library(grid)

df_raw <- data.frame(
  MS  = c("OF", "SYN", "OPSR"),
  BV  = c(3627.74, 3739.17, 4007.64),
  CC  = c(-2461.71, -2453.65, -2456.52),
  EB  = c(-61.29,  -114.15,  -95.33),
  HB  = c(-56.76,  -112.19,   -92.46),
  GB  = c(29.98,    39.63,    36.19),
  SUM = c(1077.97,1098.81 , 1399.53)
)

cat_order <- c("BV","CC","EB","HB","GB","SUM")

build_group <- function(ms, row, start_x){
  values <- as.numeric(row[cat_order])
  names(values) <- cat_order
  cum_vals <- cumsum(values)
  start_vals <- c(0, cum_vals[-length(cum_vals)])
  end_vals <- cum_vals
  sum_index <- which(cat_order == "SUM")
  start_vals[sum_index] <- 0
  end_vals[sum_index] <- values["SUM"]
  data.frame(
    MS = ms,
    CAT = cat_order,
    VAL = values,
    START = start_vals,
    END = end_vals,
    x_pos = start_x + (seq_along(values) * 1.5)
  )
}

all_groups <- bind_rows(
  build_group("OM", df_raw[1,], 0),
  build_group("CF", df_raw[2,], 10),
  build_group("OPT", df_raw[3,], 20)
)

group_labels <- all_groups %>% 
  group_by(MS) %>% 
  summarise(
    label_x = mean(x_pos), 
    label_y = 400, 
    .groups = "drop"
  )

name_map <- c("OM"="OF","CF"="SYN","OPT"="ORSR")
group_labels$MS <- name_map[group_labels$MS]

color_mapping <- c(
  BV="#1e5773",
  CC="#fff7d6",
  EB="#6d455f",
  HB="#4b7a81",
  GB="#677986",
  SUM="#DCAA2E"
)

tri_rows <- all_groups %>% filter(CAT %in% c("CC","EB","HB","GB"))
tri_w <- 0.20
tri_h <- 80

triangle_df <- bind_rows(lapply(seq_len(nrow(tri_rows)), function(i){
  row <- tri_rows[i, ]
  x_c <- row$x_pos
  if(row$VAL > 0){
    y_base <- max(row$START, row$END)
    tibble::tibble(
      x = c(x_c - tri_w, x_c + tri_w, x_c),
      y = c(y_base, y_base, y_base + tri_h),
      CAT = row$CAT,
      MS = row$MS,
      id = paste0(row$MS, "_", row$CAT, "_", i)
    )
  } else {
    y_base <- min(row$START, row$END)
    tibble::tibble(
      x = c(x_c - tri_w, x_c + tri_w, x_c),
      y = c(y_base, y_base, y_base - tri_h),
      CAT = row$CAT,
      MS = row$MS,
      id = paste0(row$MS, "_", row$CAT, "_", i)
    )
  }
}))

x_limit_max <- 33

p <- ggplot() +
  geom_rect(
    data = all_groups,
    aes(xmin = x_pos - 0.4, xmax = x_pos + 0.4,
        ymin = START, ymax = END, fill = CAT),
    color = "black"
  ) +
  geom_text(
    data = all_groups,
    aes(x = x_pos, y = ifelse(VAL >= 0, END + 200, END - 200),
        label = sprintf("%.2f", VAL)), 
    size = 4, fontface = "bold", family = "Arial" 
  ) +
  geom_polygon(
    data = triangle_df,
    aes(x = x, y = y, group = id),
    fill = "black"
  ) +
  geom_text(
    data = group_labels,
    aes(x = label_x, y = label_y, label = MS),
    size = 5, fontface = "bold", family = "Arial"
  ) +
  labs(y = expression("USD billion yr"^{-1})) +
  annotate("segment", 
           x = 0, xend = x_limit_max, 
           y = 0, yend = 0, 
           linewidth = 1) +
  annotate("segment",
           x = x_limit_max, xend = x_limit_max - 0.5, 
           y = 0, yend = -150, 
           linewidth = 1) +
  annotate("segment", 
           x = 0, xend = 0,
           y = 3400, yend = 4800, 
           arrow = arrow(length = unit(0.3, "cm"), type = "closed"),
           linewidth = 1) +
  scale_fill_manual(values = color_mapping) +
  scale_y_break(c(1600, 3400), scales = 0.5) +
  scale_y_continuous(
    limits = c(0, 4800),
    expand = c(0,0),
    breaks = c(0, 500, 1000, 1500, 3500, 4000, 4500),
    sec.axis = dup_axis(name = NULL, labels = NULL)
  ) +
  scale_x_continuous(
    limits = c(0, x_limit_max),
    expand = c(0, 0)
  ) +
  coord_cartesian(clip = "off") +
  theme_minimal(base_family = "Arial") + 
  theme(
    legend.position = "none", 
    plot.margin = margin(10, 20, 20, 20, "pt"),
    axis.title.x = element_blank(),
    axis.text.x = element_blank(),
    axis.line.x = element_blank(), 
    panel.grid = element_blank(),
    axis.title.y = element_text(size = 14, face = "bold"), 
    axis.text.y = element_text(size = 12), 
    axis.line.y.left = element_line(color = "black", linewidth = 1),
    axis.line.y.right = element_blank(),
    axis.text.y.right = element_blank(),
    axis.ticks.y.right = element_blank(),
    axis.ticks = element_line(color = "black", linewidth = 0.8)
  )

print(p)

ggsave("D:/BaiduNetdiskDownload/paper1/fig4/c/c1.png",
       width = 12, height = 4, dpi = 300, bg = "white")











library(cowplot)
library(ggplot2)


custom_legend_labels <- c(
  BV  = "Agronomic profit",
  CC  = "Agronomic cost",
  EB  = "Ecological cost",
  HB  = "Health cost",
  GB  = "Climate cost",
  SUM = "Net benefit"
)

p_legend_source <- ggplot(all_groups, aes(x = MS, y = VAL, fill = CAT)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(
    values = color_mapping,
    labels = custom_legend_labels,
    name = NULL
  ) +
  theme_minimal(base_family = "Arial") +  
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal",
    
    legend.key.width = unit(1, "cm"),    
    legend.key.height = unit(0.8, "cm"), 
    
    legend.spacing.x = unit(0.2, "cm"), 
    legend.text = element_text(
      size = 14, 
      family = "Arial",  
      margin = margin(r = 0.1, unit = "cm") 
    ),
    
    
    plot.margin = margin(0, 0, 0, 0, "cm"),       
    legend.margin = margin(0, 0, 0, 0, "cm"),     
    legend.box.margin = margin(0, 0, 0, 0, "cm")  
  ) +
  guides(fill = guide_legend(
    nrow = 1,
    byrow = TRUE,
    label.position = "right",
    label.hjust = 0.1
  ))

legend_only <- get_legend(p_legend_source)

final_layout <- ggdraw() +
  draw_grob(legend_only, x = 1.0, y = 0.5, hjust = 1, vjust = 0.5)

ggsave(
  filename = "D:/BaiduNetdiskDownload/paper1/fig4/c/c_legend.png",
  plot = final_layout, 
  width = 14,          
  height = 0.6, 
  
  dpi = 300,
  bg = "white"
)













rm(list = ls())

library(ggplot2)
library(cowplot)
library(magick)

path_c <- "D:/BaiduNetdiskDownload/paper1/fig4/c/c1.png"
path_legend <- "D:/BaiduNetdiskDownload/paper1/fig4/c/c_legend.png"

img_c <- image_read(path_c)
img_legend <- image_read(path_legend)

info_c <- image_info(img_c)
info_legend <- image_info(img_legend)

ratio_c <- info_c$height / info_c$width
ratio_legend <- info_legend$height / info_legend$width

target_width <- 18  

total_height <- target_width * (ratio_c + ratio_legend)

p1 <- ggdraw() + draw_image(img_c)
p2 <- ggdraw() + draw_image(img_legend)

combined_plot <- plot_grid(
  p1, p2, 
  ncol = 1, 
  align = "v", 
  rel_heights = c(ratio_c, ratio_legend)
)

output_path <- "D:/BaiduNetdiskDownload/paper1/fig4/c/c2.png"

ggsave(
  filename = output_path, 
  plot = combined_plot, 
  width = target_width, 
  height = total_height, 
  units = "in",        
  dpi = 300,           
  limitsize = FALSE    
)

message(paste("图片已合成并保存至:", output_path))













rm(list = ls())
library(ggplot2)
library(cowplot)
library(magick)
path_ab <- "D:/BaiduNetdiskDownload/paper1/fig4/b/ab.png"
path_c  <- "D:/BaiduNetdiskDownload/paper1/fig4/c/c3.png"

if(file.exists(path_ab) & file.exists(path_c)){
  img_ab <- image_read(path_ab)
  img_c  <- image_read(path_c)
  
  info_ab <- image_info(img_ab)
  info_c  <- image_info(img_c)
  ratio_ab <- info_ab$height / info_ab$width
  ratio_c  <- info_c$height / info_c$width
  
  target_width_cm <- 18
  height_ab_cm <- target_width_cm * ratio_ab
  height_c_cm  <- target_width_cm * ratio_c
  total_height_cm <- height_ab_cm + height_c_cm
  
  p1 <- ggdraw() + draw_image(img_ab)
  
  p2 <- ggdraw() + 
    draw_image(img_c) +
    draw_label("c", x = 0.005, y = 0.98, hjust = 0, vjust = 1, 
               size = 15, fontface = "bold", fontfamily = "Arial")
  combined_plot <- plot_grid(
    p1, p2, 
    ncol = 1, 
    align = "v", 
    rel_heights = c(height_ab_cm, height_c_cm) 
  )
  
  output_path <- "D:/BaiduNetdiskDownload/paper1/fig4/1.png"
  
  ggsave(
    filename = output_path,
    plot = combined_plot,
    width = target_width_cm,
    height = total_height_cm,
    units = "cm",
    dpi = 300,
    limitsize = FALSE
  )
  
  message(paste("✅", output_path))
  
} else {
  message("")
}