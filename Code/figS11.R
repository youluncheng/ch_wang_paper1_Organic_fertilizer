
library(tidyverse)
library(showtext)  

showtext_auto()

df <- tibble(
  Crop = c("Maize","Maize","Maize","Maize"),
  NR   = c("NOx","NH3","NO2","L&R"),
  SYN  = c(0.348, 4.497, 0.507, 4.623),
  OPSR = c(0.292, 3.786, 0.349, 3.575)
)

df_long <- df %>%
  pivot_longer(
    cols = c(SYN, OPSR),
    names_to = "Treatment",
    values_to = "Value"
  )

df_long$NR <- factor(
  df_long$NR,
  levels = c("NOx", "NO2", "NH3", "L&R")
)

df_long$Treatment <- factor(
  df_long$Treatment,
  levels = c("SYN", "OPSR")
)

p <- ggplot(df_long, aes(x = Treatment, y = Value, fill = NR)) +
  geom_bar(
    stat = "identity",
    width = 0.4,
    color = "black"
  ) +
  annotate(
    "text",
    x = 2,
    y = 10,
    label = "Maize",
    size = 26,              
    hjust = 0,             
    family = "Arial",
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(
      "NOx" = "#834e64",
      "NO2" = "#988eaf",
      "NH3" = "#b6cee3",
      "L&R" = "#d2edf7"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, by = 2),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = NULL,
    y = expression("Nitrogen loss (billion kg N ha"^-1*")")
  ) +
  theme_classic(base_size = 14) +
  theme(
    text = element_text(family = "Arial"),
    axis.text.x = element_text(size = 52, color = "black"),
    axis.text.y = element_text(size = 52, color = "black"),
    axis.title.y = element_text(size = 52),
    legend.position = "none"
  )


print(p)

ggsave(
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/MAIZE.png", 
  plot = p,
  width = 6,
  height = 8,
  units = "in"
)











library(tidyverse)
library(showtext)  

showtext_auto()

df <- tibble(
  Crop = c("Rice","Rice","Rice","Rice"),
  NR   = c("NOx","NH3","NO2","L&R"),
  SYN  = c(0.270, 3.488, 0.393, 3.586),
  OPSR = c(0.226, 2.937, 0.271, 2.773)
)

df_long <- df %>%
  pivot_longer(
    cols = c(SYN, OPSR),
    names_to = "Treatment",
    values_to = "Value"
  )

df_long$NR <- factor(
  df_long$NR,
  levels = c("NOx", "NO2", "NH3", "L&R")
)

df_long$Treatment <- factor(
  df_long$Treatment,
  levels = c("SYN", "OPSR")
)

p <- ggplot(df_long, aes(x = Treatment, y = Value, fill = NR)) +
  geom_bar(
    stat = "identity",
    width = 0.4,
    color = "black"
  ) +
  annotate(
    "text",
    x = 2,
    y = 10,
    label = "Rice",
    size = 26,              
    hjust = 0,            
    family = "Arial",
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(
      "NOx" = "#834e64",
      "NO2" = "#988eaf",
      "NH3" = "#b6cee3",
      "L&R" = "#d2edf7"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, by = 2),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = NULL,
    y = expression("Nitrogen loss (billion kg N ha"^-1*")")
  ) +
  theme_classic(base_size = 14) +
  theme(
    text = element_text(family = "Arial"),
    axis.text.x = element_text(size = 52, color = "black"),
    axis.text.y = element_text(size = 52, color = "black"),
    axis.title.y = element_text(size = 52),
    legend.position = "none"
  )

print(p)
ggsave(
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/RICE.png",  
  plot = p,
  width = 6,
  height = 8,
  units = "in"
)









library(tidyverse)
library(showtext)  
showtext_auto()
df <- tibble(
  Crop = c("Wheat","Wheat","Wheat","Wheat"),
  NR   = c("NOx","NH3","NO2","L&R"),
  SYN  = c(0.331, 4.267, 0.481, 4.388),
  OPSR = c(0.277, 3.593, 0.331, 3.393)
)

df_long <- df %>%
  pivot_longer(
    cols = c(SYN, OPSR),
    names_to = "Treatment",
    values_to = "Value"
  )

df_long$NR <- factor(
  df_long$NR,
  levels = c("NOx", "NO2", "NH3", "L&R")
)

df_long$Treatment <- factor(
  df_long$Treatment,
  levels = c("SYN", "OPSR")
)

p <- ggplot(df_long, aes(x = Treatment, y = Value, fill = NR)) +
  geom_bar(
    stat = "identity",
    width = 0.4,
    color = "black"
  ) +
  annotate(
    "text",
    x = 2,
    y = 10,
    label = "Wheat",
    size = 26,            
    hjust = 0,          
    family = "Arial",
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(
      "NOx" = "#834e64",
      "NO2" = "#988eaf",
      "NH3" = "#b6cee3",
      "L&R" = "#d2edf7"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, by = 2),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = NULL,
    y = expression("Nitrogen loss (billion kg N ha"^-1*")")
  ) +
  theme_classic(base_size = 14) +
  theme(
    text = element_text(family = "Arial"),
    axis.text.x = element_text(size = 52, color = "black"),
    axis.text.y = element_text(size = 52, color = "black"),
    axis.title.y = element_text(size = 52),
    legend.position = "none"
  )
print(p)
ggsave(
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/WHATE.png", 
  plot = p,
  width = 6,
  height = 8,
  units = "in"
)







library(cowplot)
library(magick)

img_a <- magick::image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/MAIZE.png")
img_b <- magick::image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/WHATE.png")
img_c <- magick::image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/RICE.png")

plot_a <- ggdraw() + draw_image(img_a) + draw_label("a", x = 0.02, y = 0.98, hjust = 0, vjust = 1, size = 28, fontface = "bold")
plot_b <- ggdraw() + draw_image(img_b) + draw_label("b", x = 0.02, y = 0.98, hjust = 0, vjust = 1, size = 28, fontface = "bold")
plot_c <- ggdraw() + draw_image(img_c) + draw_label("c", x = 0.02, y = 0.98, hjust = 0, vjust = 1, size = 28, fontface = "bold")

combined <- plot_grid(plot_a, plot_b, plot_c, nrow = 1, align = "h", axis = "tb")
ggsave("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/S图.png",
       plot = combined,
       width = 17.9,
       height = 8,     
       units = "cm",
       dpi = 300)









library(cowplot)
p_legend <- ggplot(df_long, aes(x = Treatment, y = Value, fill = NR)) +
  geom_bar(stat = "identity", width = 0.8, color = "black") +
  scale_fill_manual(
    values = c(
      "NOx" = "#834e64",
      "NO2" = "#988eaf",
      "NH3" = "#b6cee3",
      "L&R" = "#d2edf7"
    ),
    labels = c(
      "NO\u2093",
      "NO\u2082",
      "NH\u2083",
      "L&R"
    )
  ) +
  theme_classic(base_size = 14) +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = element_blank(),
    legend.text = element_text(size = 10, family = "Arial"),
    legend.key.width = unit(0.8, "cm"),
    legend.spacing.x = unit(0.8, "cm"),
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.background = element_blank(),
    panel.grid = element_blank()
  )

legend <- get_legend(p_legend)

library(grid)
grid.newpage()
grid.draw(legend)
ggsave("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/legend_horizontal.png",
       plot = legend,
       width = 17.9,
       height = 2,  
       units = "cm",
       dpi = 300)






library(magick)
library(cowplot)
img1 <- image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/S图.png")
img2 <- image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/legend_horizontal.png")

plot1 <- ggdraw() + draw_image(img1)
plot2 <- ggdraw() + draw_image(img2, scale = 0.6)

combined <- plot_grid(plot1, plot2, ncol = 1, align = "v",
                      rel_heights = c(1, 0.4))

print(combined)
ggsave("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/combined_vertical.png",
       plot = combined,
       width = 17.9,
       height = 10,
       units = "in",
       dpi = 300)
