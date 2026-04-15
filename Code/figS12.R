################### maize-EB #######################
library(tidyverse)
library(showtext) 
showtext_auto()
df <- tibble(
  Crop = c ("Maize","Maize","Maize","Maize"),
  NR = c ("NOx","NH3","NO2","L&R"),
  SYN = c (3.559, 35.163, 0.674, 2.497),
  OPSR = c (2.984, 29.609, 0.464, 1.930)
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
    y = 45,
    label = "Maize",
    size = 26,            
    hjust = 0,         
    family = "Arial",
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(
      "NOx" = "#ffe3cf",
      "NO2" = "#988eaf",
      "NH3" = "#f4e3f9",
      "L&R" = "#334a52"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 45),
    breaks = seq(0, 45, by = 9),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = NULL,
    y = expression("Ecological cost (US$ billion ha"^-1*")")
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
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/maize-EB.png", 
  plot = p,
  width = 6,
  height = 6,
  units = "in"
)




################### Rice-EB #######################
library(tidyverse)
library(showtext) 
showtext_auto()

df <- tibble(
  Crop = c ("Rice","Rice","Rice","Rice"),
  NR = c ("NOx","NH3","NO2","L&R"),
  SYN = c (2.761, 27.278, 0.523, 1.937),
  OPSR = c (2.315, 22.969, 0.360, 1.498)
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
    y = 45,
    label = "Rice",
    size = 26,            
    hjust = 0,           
    family = "Arial",
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(
      "NOx" = "#ffe3cf",
      "NO2" = "#988eaf",
      "NH3" = "#f4e3f9",
      "L&R" = "#334a52"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 45),
    breaks = seq(0, 45, by = 9),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = NULL,
    y = expression("Ecological cost (US$ billion ha"^-1*")")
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
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/rice-EB.png", 
  plot = p,
  width = 6,
  height = 6,
  units = "in"
)





















################### Wheat-EB #######################
library(tidyverse)
library(showtext) 

showtext_auto()
df <- tibble(
  Crop = c ("Wheat","Wheat","Wheat","Wheat"),
  NR = c ("NOx","NH3","NO2","L&R"),
  SYN = c (3.377, 33.372, 0.640, 2.369),
  OPSR = c (2.832, 28.100, 0.440, 1.832)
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
    y = 45,
    label = "Wheat",
    size = 26,             
    hjust = 0,            
    family = "Arial",
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(
      "NOx" = "#ffe3cf",
      "NO2" = "#988eaf",
      "NH3" = "#f4e3f9",
      "L&R" = "#334a52"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 45),
    breaks = seq(0, 45, by = 9),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = NULL,
    y = expression("Ecological cost (US$ billion ha"^-1*")")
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
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/wheat-EB.png",  
  plot = p,
  width = 6,
  height = 6,
  units = "in"
)





library(cowplot)
library(magick) 

img_a <- magick::image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/maize-EB.png")
img_b <- magick::image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/wheat-EB.png")
img_c <- magick::image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/rice-EB.png")

plot_a <- ggdraw() + draw_image(img_a) + draw_label("a", x = 0.02, y = 0.98, hjust = 0, vjust = 1, size = 28, fontface = "bold")
plot_b <- ggdraw() + draw_image(img_b) + draw_label("b", x = 0.02, y = 0.98, hjust = 0, vjust = 1, size = 28, fontface = "bold")
plot_c <- ggdraw() + draw_image(img_c) + draw_label("c", x = 0.02, y = 0.98, hjust = 0, vjust = 1, size = 28, fontface = "bold")
combined <- plot_grid(plot_a, plot_b, plot_c, nrow = 1, align = "h", axis = "tb")

ggsave("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/EB.png",
       plot = combined,
       width = 17.9,
       height = 6,   
       units = "cm",
       dpi = 300)






library(cowplot)
p_legend <- ggplot(df_long, aes(x = Treatment, y = Value, fill = NR)) +
  geom_bar(stat = "identity", width = 0.8, color = "black") +
  scale_fill_manual(
    values = c(
      "NOx" = "#ffe3cf",
      "NO2" = "#988eaf",
      "NH3" = "#f4e3f9",
      "L&R" = "#334a52"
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
ggsave("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/图例.png",
       plot = legend,
       width = 17.9,
       height = 2,  
       units = "cm",
       dpi = 300)











################### maize-HB #######################
library(tidyverse)
library(showtext)

showtext_auto()
df <- tibble(
  Crop = c ("maize","maize","maize","maize"),
  NR = c ("NOx","NH3","NO2","L&R"),
  SYN = c (8.154, 23.562, 0.674, 8.784),
  OPSR = c (6.835, 19.840, 0.464, 6.792)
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
    y = 45,
    label = "Maize",
    size = 26,              
    hjust = 0,         
    family = "Arial",
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(
      "NOx" = "#ffe3cf",
      "NO2" = "#988eaf",
      "NH3" = "#f4e3f9",
      "L&R" = "#334a52"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 45),
    breaks = seq(0, 45, by = 9),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = NULL,
    y = expression("Health cost (US$ billion ha"^-1*")")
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
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/maize-HB.png", 
  plot = p,
  width = 6,
  height = 6,
  units = "in"
)


















################### Rice-HB #######################
library(tidyverse)
library(showtext) 

showtext_auto()
df <- tibble(
  Crop = c ("Rice水","Rice","Rice","Rice"),
  NR = c ("NOx","NH3","NO2","L&R"),
  SYN = c (6.326, 18.278, 0.523, 6.814),
  OPSR = c (5.302, 15.391, 0.360, 5.269)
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
    y = 45,
    label = "Rice",
    size = 26,             
    hjust = 0,             
    family = "Arial",
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(
      "NOx" = "#ffe3cf",
      "NO2" = "#988eaf",
      "NH3" = "#f4e3f9",
      "L&R" = "#334a52"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 45),
    breaks = seq(0, 45, by = 9),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = NULL,
    y = expression("Health cost (US$ billion ha"^-1*")")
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
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/rice-HB.png",  
  plot = p,
  width = 6,
  height = 6,
  units = "in"
)






################### Wheat-HB #######################
library(tidyverse)
library(showtext)

showtext_auto()
df <- tibble(
  Crop = c ("Wheat","Wheat","Wheat","Wheat"),
  NR = c ("NOx","NH3","NO2","L&R"),
  SYN = c (7.739, 22.361, 0.640, 8.337),
  OPSR = c (6.486, 18.829, 0.440, 6.446)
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
    y = 45,
    label = "Wheat",
    size = 26,              
    hjust = 0,          
    family = "Arial",
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(
      "NOx" = "#ffe3cf",
      "NO2" = "#988eaf",
      "NH3" = "#f4e3f9",
      "L&R" = "#334a52"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 45),
    breaks = seq(0, 45, by = 9),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = NULL,
    y = expression("Health cost (US$ billion ha"^-1*")")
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
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/wheat-HB.png",  
  plot = p,
  width = 6,
  height = 6,
  units = "in"
)





library(cowplot)
library(magick) 
img_a <- magick::image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/maize-HB.png")
img_b <- magick::image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/wheat-HB.png")
img_c <- magick::image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/rice-HB.png")
plot_a <- ggdraw() + draw_image(img_a) + draw_label("d", x = 0.02, y = 0.98, hjust = 0, vjust = 1, size = 28, fontface = "bold")
plot_b <- ggdraw() + draw_image(img_b) + draw_label("e", x = 0.02, y = 0.98, hjust = 0, vjust = 1, size = 28, fontface = "bold")
plot_c <- ggdraw() + draw_image(img_c) + draw_label("f", x = 0.02, y = 0.98, hjust = 0, vjust = 1, size = 28, fontface = "bold")
combined <- plot_grid(plot_a, plot_b, plot_c, nrow = 1, align = "h", axis = "tb")
ggsave("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/HHB.png",
       plot = combined,
       width = 17.9,
       height = 6,     
       units = "cm",
       dpi = 300)






################### Maize-cB #######################
library(tidyverse)
library(showtext)  

showtext_auto()
df <- tibble(
  Crop = c ("Maize", "Maize", "Maize"),
  NR = c ("NOx", "NH3", "NO2"),
  SYN = c (-4.037, -17.357, 6.850),
  OPSR = c (-3.384, -14.615, 4.716)
)                                         

df_long <- df %>%
  pivot_longer(
    cols = c(SYN, OPSR),
    names_to = "Treatment",
    values_to = "Value"
  ) %>%
  filter(NR != "L&R")  

df_long$NR <- factor(
  df_long$NR,
  levels = c("NOx", "NO2", "NH3")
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
      "NOx" = "#ffe3cf",
      "NO2" = "#988eaf",
      "NH3" = "#f4e3f9"
    )
  ) +
  scale_y_continuous(
    limits = c(-30, 10),
    breaks = seq(-30, 10, by = 10),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = NULL,
    y = expression("Climate cost (US$ billion ha"^-1*")")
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
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/maize-CB.png",
  plot = p,
  width = 6,
  height = 6,
  units = "in"
)














################### Rice-cB #######################
library(tidyverse)
library(showtext)

showtext_auto()
df <- tibble(
  Crop = c ("Rice", "Rice", "Rice"),
  NR = c ("NOx", "NH3", "NO2"),
  SYN = c (-3.132, -13.464, 5.314),
  OPSR = c (-2.625, -11.338, 3.659)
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
      "NOx" = "#ffe3cf",
      "NO2" = "#988eaf",
      "NH3" = "#f4e3f9",
      "L&R" = "#334a52"
    )
  ) +
  scale_y_continuous(
    limits = c(-30, 10),
    breaks = seq(-30, 10, by = 10),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = NULL,
    y = expression("Climate cost (US$ billion ha"^-1*")")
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
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/rice-CB.png", 
  plot = p,
  width = 6,
  height = 6,
  units = "in"
)























################### Wheat-cB #######################
library(tidyverse)
library(showtext) 

showtext_auto()

df <- tibble(
  Crop = c("Wheat", "Wheat", "Wheat"),
  NR = c("NOx", "NH3", "NO2"),
  SYN = c(-3.831, -16.472, 6.501),
  OPSR = c(-3.211, -13.871, 4.476)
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
      "NOx" = "#ffe3cf",
      "NO2" = "#988eaf",
      "NH3" = "#f4e3f9",
      "L&R" = "#334a52"
    )
  ) +
  scale_y_continuous(
    limits = c(-30, 10),
    breaks = seq(-30, 10, by = 10),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = NULL,
    y = expression("Climate cost (US$ billion ha"^-1*")")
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
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/wheat-CB.png",  
  plot = p,
  width = 6,
  height = 6,
  units = "in"
)





library(cowplot)
library(magick) 
img_a <- magick::image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/maize-CB.png")
img_b <- magick::image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/wheat-CB.png")
img_c <- magick::image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/rice-CB.png")
plot_a <- ggdraw() + draw_image(img_a) + draw_label("g", x = 0.02, y = 0.98, hjust = 0, vjust = 1, size = 28, fontface = "bold")
plot_b <- ggdraw() + draw_image(img_b) + draw_label("h", x = 0.02, y = 0.98, hjust = 0, vjust = 1, size = 28, fontface = "bold")
plot_c <- ggdraw() + draw_image(img_c) + draw_label("i", x = 0.02, y = 0.98, hjust = 0, vjust = 1, size = 28, fontface = "bold")
combined <- plot_grid(plot_a, plot_b, plot_c, nrow = 1, align = "h", axis = "tb")
ggsave("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/CB.png",
       plot = combined,
       width = 17.9,
       height = 6,  
       units = "cm",
       dpi = 300)
































library(magick)
library(cowplot)

img1 <- image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/EB.png")
img2 <- image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/HHB.png")
img3 <- image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/CB.png")

plot1 <- ggdraw() + draw_image(img1)
plot2 <- ggdraw() + draw_image(img2)
plot3 <- ggdraw() + draw_image(img3)
combined <- plot_grid(plot1, plot2, plot3, ncol = 1, align = "v")

print(combined)
ggsave(
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/总.png",
  plot = combined,
  width = 17.9,
  height = NA,  
  units = "cm",
  dpi = 300
)







library(magick)
library(cowplot)

img1 <- image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/总.png")
img2 <- image_read("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/图例.png")

plot1 <- ggdraw() + draw_image(img1)
plot2 <- ggdraw() + draw_image(img2, scale = 0.4)

combined <- plot_grid(plot1, plot2, ncol = 1, align = "v",
                      rel_heights = c(1, 0.2))

print(combined)

ggsave("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S12/总总.png",
       plot = combined,
       width = 17.9,
       height = 10,
       units = "in",
       dpi = 300)




