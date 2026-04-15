
library(tidyverse)
library(sf)
library(data.table)
library(readxl)
library(rnaturalearth)
library(scales)
library(openxlsx)

sf::sf_use_s2(FALSE)

site <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet=3)
site <- as.data.table(site)

site <- site %>%
  mutate(duration = as.numeric(duration),
         duration = case_when(
           duration < 5 ~ "<5",
           duration >= 5 & duration <= 10 ~ "5-10",
           duration > 10 ~ ">10",
           TRUE ~ NA_character_
         ))

site$duration <- factor(site$duration, levels=c("<5","5-10",">10"))

world <- ne_countries(scale="medium", returnclass="sf")

site_sf <- site %>%
  filter(!is.na(lon), !is.na(lat)) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326)

site_country <- site_sf %>%
  mutate(country_index = st_nearest_feature(., world)) %>%
  mutate(name = world$name[country_index]) %>%
  st_set_geometry(NULL)

top_countries <- site_country %>%
  group_by(name) %>%
  summarise(count = n(), .groups="drop") %>%
  arrange(desc(count)) %>%
  slice(1:8)

country_levels <- top_countries$name[order(-top_countries$count)]

pie_data <- site_country %>%
  filter(name %in% top_countries$name) %>%
  group_by(name, duration) %>%
  summarise(n = n(), .groups='drop') %>%
  group_by(name) %>%
  mutate(fraction = n / sum(n))

pie_data$name <- factor(pie_data$name, levels = country_levels)

save_path <- "D:/BaiduNetdiskDownload/paper1/fig1/duration/"

if(!dir.exists(save_path)) {
  dir.create(save_path, recursive = TRUE)
}

for(cn in unique(pie_data$name)) {
  
  dat <- pie_data %>% filter(name == cn) %>%
    arrange(duration) %>%
    mutate(ymax = cumsum(fraction),
           ymin = lag(ymax, default = 0),
           ymid = (ymax + ymin)/2)
  
  p <- ggplot(dat, aes(x=2, y=fraction, fill=duration)) +
    geom_bar(stat='identity', width=1, color="white") +
    geom_text(aes(x=3, y=ymid,
                  label=scales::percent(fraction, accuracy=1)),
              size=6) +
    coord_polar(theta='y') +
    xlim(0.5, 3.8) +
    theme_void() +
    scale_fill_manual(values=c("<5"="#d59b17",
                               "5-10"="#a78d65",
                               ">10"="#DEE19A")) +
    labs(title = cn, fill = "Duration") +
    theme(legend.position = "none",
          plot.title = element_text(hjust=0.5, size=14, face="bold"))

  ggsave(filename = paste0(save_path, "", cn, ".png"),
         plot = p,
         width = 3, height = 3, dpi = 300,
         bg = "transparent")
}

write.xlsx(pie_data, paste0(save_path, ".xlsx"))



library(cowplot)


p_legend <- ggplot(pie_data, aes(x=2, y=fraction, fill=duration)) +
  geom_bar(stat='identity') +
  scale_fill_manual(
    values=c("<5"="#d59b17", "5-10"="#a78d65", ">10"="#DEE19A"),
    name = "Duration:"  
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal",
    legend.text = element_text(size = 8), 
    legend.title = element_text(size = 9, face = "bold"),

    legend.key.size = unit(0.3, "cm"),

    legend.spacing.x = unit(0, "cm"), 
    legend.margin = margin(0, 0, 0, 0),
    legend.box.margin = margin(0, 0, 0, 0)
  ) +
  guides(fill = guide_legend(
    nrow = 1, 
    title.position = "left", 
    label.position = "right",
    keywidth = unit(0.1, "cm"),
    keyheight = unit(0.1, "cm")
  ))

legend_only <- get_legend(p_legend)

ggsave(filename = paste0(save_path, "legend_6cm_compact.png"),
       plot = legend_only,
       width = 6 / 2.54,      
       height = 0.8 / 2.54,   
       dpi = 600,
       bg = "transparent")























library(tidyverse)
library(sf)
library(data.table)
library(readxl)
library(rnaturalearth)
library(scales)
library(openxlsx)

sf::sf_use_s2(FALSE)


site <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet=3)
site <- as.data.table(site)

site[OF_type=='Compost', OF_type:='Compost']
site[OF_type=='Manure', OF_type:='Manure']
site[OF_type=='green manure', OF_type:='Green manure']
site$OF_type <- factor(site$OF_type, levels=c("Compost","Manure","Green manure"))

world <- ne_countries(scale="medium", returnclass="sf")

site_sf <- site %>%
  filter(!is.na(lon), !is.na(lat)) %>%
  st_as_sf(coords=c("lon","lat"), crs=4326)

site_country <- site_sf %>%
  mutate(country_index = st_nearest_feature(., world)) %>%
  mutate(name = world$name[country_index]) %>%
  st_set_geometry(NULL)

top_countries <- site_country %>%
  group_by(name) %>%
  summarise(count = n(), .groups="drop") %>%
  arrange(desc(count)) %>%
  slice(1:8)

country_levels <- top_countries$name[order(-top_countries$count)]

pie_data <- site_country %>%
  filter(name %in% top_countries$name) %>%
  group_by(name, OF_type) %>%
  summarise(n = n(), .groups='drop') %>%
  group_by(name) %>%
  mutate(fraction = n / sum(n))

pie_data$name <- factor(pie_data$name, levels = country_levels)

save_path <- "D:/BaiduNetdiskDownload/paper1/fig1/OF_type/"

if(!dir.exists(save_path)) {
  dir.create(save_path, recursive = TRUE)
}

for(cn in unique(pie_data$name)) {
  
  dat <- pie_data %>% filter(name == cn) %>%
    arrange(OF_type) %>%
    mutate(ymax = cumsum(fraction),
           ymin = lag(ymax, default = 0),
           ymid = (ymax + ymin)/2)
  
  p <- ggplot(dat, aes(x=2, y=fraction, fill=OF_type)) +
    geom_bar(stat='identity', width=1, color="white") +
    geom_text(aes(x=3, y=ymid,
                  label=scales::percent(fraction, accuracy=1)),
              size=6) +
    coord_polar(theta='y') +
    xlim(0.5, 3.8) +
    theme_void() +
    scale_fill_manual(values=c("Compost"="#bfa5a5",
                               "Manure"="#574142",
                               "Green manure"="#8c0b2d")) +
    labs(title = cn) +   
    theme(legend.position = "none",   
          plot.title = element_text(hjust=0.5, size=14, face="bold"))
  
  ggsave(filename = paste0(save_path, "", cn, ".png"),
         plot = p,
         width = 3, height = 3, dpi = 300,
         bg = "transparent")
}


write.xlsx(pie_data, paste0(save_path, ".xlsx"))

library(cowplot)

p_legend <- ggplot(pie_data, aes(x=2, y=fraction, fill=OF_type)) +
  geom_bar(stat='identity') +
  scale_fill_manual(
    values=c("Compost"="#bfa5a5",
             "Manure"="#574142",
             "Green manure"="#8c0b2d"),
    name = "OF:"  
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal",

    legend.text = element_text(size = 8), 
    legend.title = element_text(size = 9, face = "bold"),

    legend.key.size = unit(0.3, "cm"),

    legend.spacing.x = unit(0, "cm"), 
    legend.margin = margin(0, 0, 0, 0),
    legend.box.margin = margin(0, 0, 0, 0)
  ) +

  guides(fill = guide_legend(
    nrow = 1, 
    title.position = "left", 
    label.position = "right",
    keywidth = unit(0.1, "cm"),
    keyheight = unit(0.1, "cm")
  ))

legend_only <- get_legend(p_legend)

ggsave(filename = paste0(save_path, "legend_6cm_compact.png"),
       plot = legend_only,
       width = 6 / 2.54,     
       height = 0.8 / 2.54,  
       dpi = 600,
       bg = "transparent")

















library(tidyverse)
library(sf)
library(data.table)
library(readxl)
library(rnaturalearth)
library(scales)
library(openxlsx)

sf::sf_use_s2(FALSE)

site <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet=3)
site <- as.data.table(site)

site[crop_type=='rice', crop_type:='Rice']
site[crop_type=='wheat', crop_type:='Wheat']
site[crop_type=='maize', crop_type:='Maize']
names(site)[names(site)=="crop_type"] <- "Crop type"
site$`Crop type` <- factor(site$`Crop type`, levels=c("Rice","Wheat","Maize"))

world <- ne_countries(scale="medium", returnclass="sf")

site_sf <- site %>%
  filter(!is.na(lon), !is.na(lat)) %>%
  st_as_sf(coords=c("lon","lat"), crs=4326)

site_country <- site_sf %>%
  mutate(country_index = st_nearest_feature(., world)) %>%
  mutate(name = world$name[country_index]) %>%
  st_set_geometry(NULL)

top_countries <- site_country %>%
  group_by(name) %>%
  summarise(count = n(), .groups="drop") %>%
  arrange(desc(count)) %>%
  slice(1:8)

country_levels <- top_countries$name[order(-top_countries$count)]

pie_data <- site_country %>%
  filter(name %in% top_countries$name) %>%
  group_by(name, `Crop type`) %>%
  summarise(n = n(), .groups='drop') %>%
  group_by(name) %>%
  mutate(fraction = n / sum(n))

pie_data$name <- factor(pie_data$name, levels = country_levels)

save_path <- "D:/BaiduNetdiskDownload/paper1/fig1/crop/"

if(!dir.exists(save_path)) {
  dir.create(save_path, recursive = TRUE)
}

for(cn in unique(pie_data$name)) {
  
  dat <- pie_data %>% filter(name == cn) %>%
    arrange(`Crop type`) %>%
    mutate(ymax = cumsum(fraction),
           ymin = lag(ymax, default = 0),
           ymid = (ymax + ymin)/2)
  
  p <- ggplot(dat, aes(x=2, y=fraction, fill=`Crop type`)) +
    geom_bar(stat='identity', width=1, color="white") +
    geom_text(aes(x=3, y=ymid,
                  label=scales::percent(fraction, accuracy=1)),
              size=6) +
    coord_polar(theta='y') +
    xlim(0.5, 3.8) +
    theme_void() +
    scale_fill_manual(values=c("Rice"="#676379",
                               "Wheat"="#486c70",
                               "Maize"="#94b0b3")) +
    labs(title = cn) +
    theme(legend.position = "none", 
          plot.title = element_text(hjust=0.5, size=14, face="bold"))
  ggsave(filename = paste0(save_path, "", cn, ".png"),
         plot = p,
         width = 3, height = 3, dpi = 600,
         bg = "transparent")
}

write.xlsx(pie_data, paste0(save_path, ".xlsx"))

library(cowplot)

p_legend <- ggplot(pie_data, aes(x=2, y=fraction, fill=`Crop type`)) +
  geom_bar(stat='identity') +
  scale_fill_manual(
    values=c("Rice"="#676379",
             "Wheat"="#486c70",
             "Maize"="#94b0b3"),
    name = "Crop:"  
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal",
    legend.text = element_text(size = 8), 
    legend.title = element_text(size = 9, face = "bold"),
    legend.key.size = unit(0.3, "cm"),
    legend.spacing.x = unit(0, "cm"), 
    legend.margin = margin(0, 0, 0, 0),
    legend.box.margin = margin(0, 0, 0, 0)
  ) +

  guides(fill = guide_legend(
    nrow = 1, 
    title.position = "left", 
    label.position = "right",
    keywidth = unit(0.1, "cm"),
    keyheight = unit(0.1, "cm")
  ))

legend_only <- get_legend(p_legend)

ggsave(filename = paste0(save_path, "legend_6cm_compact.png"),
       plot = legend_only,
       width = 6 / 2.54,      
       height = 0.8 / 2.54,   
       dpi = 600,
       bg = "transparent")

















library(ggfx)
library(tidyverse)
library(sf)
library(data.table)
library(readxl)
library(rnaturalearth)
library(ggspatial)

sf::sf_use_s2(FALSE)

site <- read_xlsx(
  'D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx',
  sheet = 3
)
site <- as.data.table(site)

site[crop_type == 'rice',  crop_type := 'Rice']
site[crop_type == 'wheat', crop_type := 'Wheat']
site[crop_type == 'maize', crop_type := 'Maize']
names(site)[names(site) == "crop_type"] <- "Crop type"
site$`Crop type` <- factor(
  site$`Crop type`,
  levels = c("Rice", "Wheat", "Maize")
)

site_sf <- site %>%
  filter(!is.na(lon), !is.na(lat)) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326)

world <- ne_countries(scale = "medium", returnclass = "sf")
crs_winkel <- "+proj=wintri +lon_0=0 +datum=WGS84"

world_sf <- st_transform(world, crs = crs_winkel)
site_sf  <- st_transform(site_sf, crs = crs_winkel)

generate_curved_latitudes <- function(latitudes, crs_target) {
  map_dfr(latitudes, function(lat) {
    lons <- seq(-179.99, 179.99, by = 0.1)
    df <- tibble(lon = lons, lat = lat)
    st_as_sf(df, coords = c("lon", "lat"), crs = 4326) %>%
      summarise(do_union = FALSE) %>%
      st_cast("LINESTRING") %>%
      mutate(type = "latitude") %>%
      st_transform(crs = crs_target)
  })
}

generate_longitudes <- function(longitudes, crs_target) {
  map_dfr(longitudes, function(lon) {
    lats <- seq(-89, 89, by = 0.1)
    df <- tibble(lon = lon, lat = lats)
    st_as_sf(df, coords = c("lon", "lat"), crs = 4326) %>%
      summarise(do_union = FALSE) %>%
      st_cast("LINESTRING") %>%
      mutate(type = "longitude") %>%
      st_transform(crs = crs_target)
  })
}

lat_lines <- generate_curved_latitudes(seq(-60, 60, by = 30), crs_winkel)
lon_lines <- generate_longitudes(seq(-150, 150, by = 60), crs_winkel)

site_country <- site_sf %>%
  mutate(country_index = st_nearest_feature(., world_sf)) %>%
  mutate(name = world_sf$name[country_index])

top_countries <- site_country %>%
  st_set_geometry(NULL) %>%
  group_by(name) %>%
  summarise(count = n()) %>%
  arrange(desc(count)) %>%
  slice(1:8)

label_positions <- world_sf %>%
  filter(name %in% top_countries$name) %>%
  st_centroid(of_largest_polygon = TRUE) %>%
  left_join(top_countries, by = "name") %>%
  arrange(desc(count)) %>%
  mutate(rank = row_number())

label_positions_shifted <- label_positions %>%
  st_as_sf() %>%
  mutate(geometry = geometry + c(3e5, -3e5)) %>%
  st_set_crs(st_crs(label_positions))

final_plot <- ggplot() +
  with_shadow(
    geom_sf(
      data = world_sf,
      fill = "#A1B9BC",
      color = "#A1B9BC",
      linewidth = 0.3
    ),
    sigma = 8,
    x_offset = 0,
    y_offset = 0,
    colour = "#A0C4FF"
  ) +
  geom_sf(
    data = lat_lines,
    color = "#D4DDDD",
    linewidth = 1,
    linetype = "dashed"
  ) +
  geom_sf(
    data = lon_lines,
    color = "#D4DDDD",
    linewidth = 1,
    linetype = "dashed"
  ) +
  geom_sf(
    data = site_sf,
    aes(color = `Crop type`),
    size = 10,
    shape = 20,
    alpha = 0.8
  ) +
  scale_color_manual(values = c(
    "Rice"  = "#15636C",
    "Wheat" = "#15636C",
    "Maize" = "#15636C"
  )) +
  geom_sf_text(
    data = label_positions,
    aes(label = rank),
    family = "Arial",
    color = "#670C11",
    size = 12,
    fontface = "bold"
  ) +
  geom_sf(
    data = label_positions_shifted,
    shape = 20,
    color = "#670C11",
    size = 12
  ) +
  coord_sf(
    xlim = st_bbox(world_sf)[c(1, 3)] * 0.9,
    ylim = st_bbox(world_sf)[c(2, 4)] * 0.9
  ) +
  theme_minimal() +
  theme(
    text             = element_text(family = "Arial"),
    panel.background = element_blank(),
    legend.position  = "none",
    axis.text        = element_blank(),
    axis.ticks       = element_blank(),
    axis.title       = element_blank(),
    panel.grid       = element_blank()
  )

save_path <- "D:/BaiduNetdiskDownload/paper1/fig1/.png"

ggsave(
  filename = save_path,
  plot = final_plot,
  width = 18,
  height = 10,
  dpi = 300
)






