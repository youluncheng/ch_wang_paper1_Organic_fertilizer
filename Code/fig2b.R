# ======================================================
# Donut Plot + Residual (explicit DALEX::explain)
# ======================================================
rm(list = ls())
outdir <- "D:/BaiduNetdiskDownload/"
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

outdir_by_mgmt <- outdir

base_font_size <- 25
main_line_color <- "#1D3557"
point_color <- "#457B9D"

# ----------------------------
# Libraries
# ----------------------------
library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)    
library(writexl)
library(nlme)
library(DALEX)
library(ggrepel)
library(ingredients)
library(auditor)
library(viridis)
library(magick)
library(scales)
library(grid)

# ----------------------------
# Theme (Arial)
# ----------------------------
theme_nature <- function(base_size = base_font_size, base_family = "Arial") {
  theme_bw(base_size = base_size, base_family = base_family) %+replace%
    theme(
      panel.border = element_blank(),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      axis.line = element_line(color = "black", size = 0.4),
      axis.ticks = element_line(color = "black", size = 0.3),
      axis.text = element_text(color = "black", size = base_size * 0.9, family = "Arial"),
      axis.title = element_text(face = "bold", size = base_size, family = "Arial"),
      strip.background = element_rect(fill = "transparent", color = NA),
      strip.text = element_text(face = "bold", size = base_size * 0.95, family = "Arial"),
      plot.title = element_text(hjust = 0.5, face = "bold", size = base_size * 1.3, margin = margin(b = 8), family = "Arial"),
      legend.position = "right",
      panel.background = element_rect(fill = "transparent", color = NA),
      plot.background  = element_rect(fill = "transparent", color = NA),
      legend.text = element_text(family = "Arial"),
      legend.title = element_text(family = "Arial")
    )
}

# ----------------------------
# Colors
# ----------------------------
custom_colors <- c(
  ph        = "#1a4b79",
  n_dose    = "#00739d",
  clay      = "#A90606",
  soc       = "#ffedcb",
  mat       = "#0648A9",
  map       = "#743448",
  crop_type = "#dca11d",
  of_type   = "#979BD5"
)

# ----------------------------
# Data
# ----------------------------
raw_path <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
es_out_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/yield_effectsize.xlsx"

if(file.exists(raw_path) && !file.exists(es_out_path)){
  d1_raw <- read_xlsx(raw_path, sheet = 3)
  d1_raw <- as.data.table(d1_raw)
  d2 <- d1_raw[!is.na(yieldt_mean) & !is.na(yieldc_mean)]
  CVt <- mean(d2$yieldt_sd / d2$yieldt_mean, na.rm=TRUE)
  d2[is.na(yieldt_sd), yieldt_sd := yieldt_mean * 1.25 * CVt]
  CVc <- mean(d2$yieldc_sd / d2$yieldc_mean, na.rm=TRUE)
  d2[is.na(yieldc_sd), yieldc_sd := yieldc_mean * 1.25 * CVc]
  setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
  setnames(d2, tolower(names(d2)))
  d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]
  es <- escalc(measure="ROM",
               m1i=yieldt_mean, sd1i=yieldt_sd, n1i=replication,
               m2i=yieldc_mean, sd2i=yieldc_sd, n2i=replication,
               data=d2)
  d_out <- as.data.table(es)
  d_out[, id := .I]
  d_out[, effect_percent := (exp(yi) - 1) * 100]
  write_xlsx(d_out, es_out_path)
}

d1 <- read_xlsx(es_out_path)
d1 <- as.data.table(d1)

cols <- c("mat", "map", "bd", "tn", "soc", "ph", "clay", "n_dose")
d1[, (cols) := lapply(.SD, function(x) as.numeric(as.character(x))), .SDcols = cols]
d1[, (cols) := lapply(.SD, function(x) { x[is.na(x)] <- median(x, na.rm = TRUE); x }), .SDcols = cols]

colsc <- c("crop_type", "of_type")
existing_colsc <- intersect(colsc, names(d1))
if(length(existing_colsc) > 0) d1[, (existing_colsc) := lapply(.SD, factor), .SDcols = existing_colsc]

if("managementhuigui" %in% names(d1)) {
  d1[, managementhuigui := trimws(as.character(managementhuigui))]
  d1[, managementhuigui := factor(managementhuigui)]
} else stop("Column managementhuigui not found.")

d1[, ef_sd := sqrt(vi)]
d1[, log_ef := sign(yi) * log(abs(yi) + 0.001)]
desired_ref <- "green manure"
if (desired_ref %in% levels(d1$managementhuigui)) {
  d1$managementhuigui <- relevel(d1$managementhuigui, ref = desired_ref)
  message("Reference level set to: ", desired_ref)
}

# ----------------------------
# Loop by management
# ----------------------------
management_levels <- setdiff(unique(na.omit(as.character(d1$managementhuigui))), "green manure")
log_dt <- data.table(management=character(), n=integer(), status=character(), note=character())

for(mgmt in management_levels){
  cat("\n====== Processing:", mgmt, "======\n")
  d_sub <- d1[managementhuigui == mgmt]
  n_sub <- nrow(d_sub)
  log_row <- list(management = mgmt, n = n_sub, status = "skip", note = NA_character_)
  if(n_sub < 10) { 
    log_row$note <- "Too few samples"; 
    log_dt <- rbind(log_dt, as.data.table(log_row)); 
    next 
  }
  
  sub_cols <- c("ph","n_dose","clay","soc","mat","map","crop_type","of_type")
  formula_sub <- as.formula(paste("log_ef ~", paste(sub_cols, collapse = " + "), "+ -1"))
  
  m_sub <- tryCatch({
    lme(formula_sub,
        random = ~1 | crop_type,
        weights = varFunc(~ log(ef_sd + 0.0001)),
        data = d_sub,
        na.action = na.omit)
  }, error = function(e) NULL)
  
  if(is.null(m_sub)) {
    log_row$note <- "Model fitting failed"; 
    log_dt <- rbind(log_dt, as.data.table(log_row)); 
    next 
  }
  
  model_data_sub <- na.omit(as.data.frame(d_sub[, .SD, .SDcols = c(sub_cols, "log_ef")]))
  
  explainer_sub <- DALEX::explain(
    model = m_sub,
    data = model_data_sub[, sub_cols],
    y = model_data_sub$log_ef,
    label = paste0("yield_model_", gsub("[^A-Za-z0-9_-]", "_", mgmt)),
    predict_function = function(model, newdata){
      if("crop_type" %in% names(newdata)) newdata$crop_type <- factor(newdata$crop_type, levels = levels(model_data_sub$crop_type))
      predict(model, newdata = newdata, level = 0)
    },
    verbose = FALSE
  )
  
  mgmt_safe <- gsub("[^A-Za-z0-9_-]", "_", mgmt)
  
  imp_sub <- tryCatch(
    ingredients::feature_importance(
      explainer_sub,
      loss_function = loss_root_mean_square,
      type = "difference"
    ),
    error = function(e) NULL
  )
  
  if(!is.null(imp_sub)){
    imp_data_sub <- imp_sub %>%
      group_by(variable) %>%
      summarise(dropout_loss = mean(dropout_loss, na.rm = TRUE)) %>%
      ungroup() %>%
      filter(variable %in% sub_cols) %>%
      mutate(dropout_loss = abs(dropout_loss)) %>%
      arrange(dropout_loss) %>%
      mutate(
        fraction = dropout_loss / sum(dropout_loss),
        ymax = cumsum(fraction),
        ymin = c(0, head(ymax, n=-1)),
        label_pos = (ymax + ymin)/2,
        fill_color = custom_colors[variable],
        angle = 90 - label_pos*360,
        angle = ifelse(angle < -90, angle + 180, angle),
        x_label = 3.25,
        y_label = label_pos
      )
    
    custom_labels <- c(
      ph        = "pH",
      n_dose    = "N Dose",
      clay      = "Clay",
      soc       = "SOC",
      mat       = "MAT",
      map       = "MAP",
      crop_type = "Crop Type",
      of_type   = "OF Type"
    )
    
    p_vip_sub <- ggplot(imp_data_sub,
                        aes(ymax = ymax, ymin = ymin, xmax = 4, xmin = 2.5, fill = variable)) +
      geom_rect(color = "grey35", linewidth = 0.25) +
      geom_text(
        aes(
          x = x_label,
          y = y_label,
          label = sprintf("%.3f", fraction),
          angle = angle
        ),
        size = 8,
        color = "black",
        family = "Arial",
        fontface = "bold"
      ) +
      scale_fill_manual(
        values = imp_data_sub$fill_color,
        labels = custom_labels,
        name = NULL
      ) +
      scale_y_continuous(expand = c(0,0)) +
      coord_polar(theta = "y") + xlim(0,5) + theme_void()
    
    outfile <- file.path(outdir_by_mgmt, paste0("vip_yield_", mgmt_safe, "_donut.png"))
    ggsave(p_vip_sub, filename = outfile, width = 10, height = 10, dpi = 600)
  }
  
  res_sub <- auditor::model_residual(explainer_sub)
  
  ggplot_hist <- function(obj){
    out <- data.table(label = factor(obj$`_label_`), residual = obj$`_residuals_`)
    ggplot(out, aes(x = residual, y = ..density..)) +
      geom_histogram(bins = 30, fill = "#114F6F", alpha = 0.7) +
      geom_density(linewidth = 1.2) +
      theme_nature()
  }
  
  p_res_sub <- ggplot_hist(res_sub)
  
  ggsave(
    filename = file.path(outdir_by_mgmt, paste0("residual_hist_", mgmt_safe, ".png")),
    plot = p_res_sub,
    width = 7, height = 7,
    dpi = 300,
    bg = "transparent"
  )
  
  log_row$status <- "ok"
  log_dt <- rbind(log_dt, as.data.table(log_row))
}

message("Done. Output directory: ", normalizePath(outdir))


  
  
library(png)
library(grid)
library(gridExtra)

outdir_by_mgmt <- "D:/BaiduNetdiskDownload/"
vip_files <- file.path(outdir_by_mgmt, c(
  "vip_yield_OF_donut.png",
  "vip_yield_CFN_60_100_donut.png",
  "vip_yield_CFN_30_60_donut.png",
  "vip_yield_CFN_0_30_donut.png",
  "vip_yield_CF_donut.png"
))

if(any(!file.exists(vip_files))) {
  stop("Some files do not exist. Please check the file paths.")
}

labels <- c("OF", "CFN 60-100", "CFN 30-60", "CFN 0-30", "CF")

vip_plots <- lapply(1:length(vip_files), function(i) {
  img <- png::readPNG(vip_files[i])
  plot_grob <- rasterGrob(img, interpolate = TRUE)
  
  label_grob <- textGrob(labels[i], x = unit(0.75, "npc") - unit(0.02, "npc"), y = unit(1, "npc") - unit(0.02, "npc"), 
                         just = c("right", "top"), gp = gpar(fontsize = 28, fontface = "bold", col = "black"))
  
  return(gTree(children = gList(plot_grob, label_grob)))
})

combined_plot <- do.call(grid.arrange, c(vip_plots, ncol = 1))

outfile_combined <- file.path(outdir_by_mgmt, "11.png")
ggsave(
  filename = outfile_combined,
  plot = combined_plot,
  width = 10,
  height = length(vip_plots) * 5,
  dpi = 300
)

cat("Saved:", outfile_combined, "\n")

library(png)
library(grid)
library(gridExtra)

vip_files <- file.path(outdir_by_mgmt, c(
  "residual_hist_OF.png",
  "residual_hist_CFN_60_100.png",
  "residual_hist_CFN_30_60.png",
  "residual_hist_CFN_0_30.png",
  "residual_hist_CF.png"
))

vip_plots <- lapply(vip_files, function(f) {
  img <- png::readPNG(f)
  rasterGrob(img, interpolate = TRUE)
})

combined_plot <- do.call(grid.arrange, c(vip_plots, ncol = 1))

outfile_combined <- file.path(outdir_by_mgmt, "22.png")
ggsave(
  filename = outfile_combined,
  plot = combined_plot,
  width = 10,
  height = length(vip_plots) * 5,
  dpi = 300
)

library(png)
library(grid)

vip_files <- c(
  "D:/BaiduNetdiskDownload/22.png",
  "D:/BaiduNetdiskDownload/11.png"
)

vip_plots <- lapply(vip_files, function(f) {
  if(!file.exists(f)) stop(paste("File does not exist:", f))
  img <- readPNG(f)
  rasterGrob(img, interpolate = TRUE)
})

png("D:/BaiduNetdiskDownload/1.png",
    width = 2000, height = 2000, res = 300)

grid.newpage()

pushViewport(viewport(x = 0.47, y = 0.44, width = 0.9, height = 0.9))
grid.draw(vip_plots[[1]])
popViewport()

pushViewport(viewport(x = 0.5, y = 0.45, width = 0.9, height = 0.9))
grid.draw(vip_plots[[2]])
popViewport()

dev.off()

library(magick)

img1 <- image_read("D:/BaiduNetdiskDownload/.png")
img2 <- image_read("D:/BaiduNetdiskDownload/.png")
img3 <- image_read("D:/BaiduNetdiskDownload/.png")

img1_trim <- image_trim(img1)
img2_trim <- image_trim(img2)
img3_trim <- image_trim(img3)

mid_height <- 2000
img1_trim <- image_scale(img1_trim, geometry = paste0("x", mid_height))
img2_trim <- image_scale(img2_trim, geometry = paste0("x", mid_height))
img3_trim <- image_scale(img3_trim, geometry = paste0("x", mid_height))

font_size <- 56

img1_trim <- image_annotate(
  img1_trim, "a", 
  size = font_size, 
  color = "black", 
  weight = 700,
  gravity = "northwest", 
  location = "+10+10", 
  font = "Arial"
)

img2_trim <- image_annotate(
  img2_trim, "b", 
  size = font_size, 
  color = "black", 
  weight = 700,
  gravity = "northwest", 
  location = "+10+10", 
  font = "Arial"
)

img3_trim <- image_annotate(
  img3_trim, "c", 
  size = font_size, 
  color = "black", 
  weight = 700,
  gravity = "northwest", 
  location = "+10+10", 
  font = "Arial"
)

gap_width <- 50
gap <- image_blank(width = gap_width, height = mid_height, color = "white")

merged_img <- image_append(
  c(img1_trim, gap, img2_trim, gap, img3_trim),
  stack = FALSE
)

merged_img <- image_background(merged_img, color = "white")

target_width_px <- round(17.9 / 2.54 * 300)
final_img <- image_resize(merged_img, geometry = as.character(target_width_px))

output_path <- "D:/BaiduNetdiskDownload/.png"

image_write(
  final_img,
  path = output_path,
  format = "png",
  density = "300x300"
)

message("Image merge completed.")
message("Final width: 17.9 cm (", target_width_px, " px)")
message("Saved at: ", output_path)