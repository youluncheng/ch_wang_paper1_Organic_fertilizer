rm(list = ls())

outdir <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/fig2/第二部分/"
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

base_font_size <- 20

custom_colors <- c(
  ph     = "#1a4b79",
  n_dose = "#00739d",
  clay   = "#A90606",
  soc    = "#ffedcb",
  mat    = "#0648A9",
  map    = "#743448"
)

library(data.table)
library(readxl)
library(nlme)
library(DALEX)
library(ingredients)
library(ggplot2)

custom_titles <- c(
  "ALL"        = "All",
  "OF"         = "OF",
  "CF"         = "CF",
  "CFN_0_30"   = "CFN 0-30",
  "CFN_30_60"  = "CFN 30-60",
  "CFN_60_100" = "CFN 60-100"
)

theme_nature <- function(base_size = base_font_size, base_family = "Arial") {
  theme_bw(base_size = base_size, base_family = base_family) %+replace%
    theme(
      panel.grid = element_blank(),
      axis.line = element_line(color = "black", linewidth = 0.5),
      axis.text = element_text(size = base_size * 0.9),
      axis.title = element_text(size = base_size, face = "bold"),
      plot.title = element_text(size = base_size * 1.2, face = "bold", hjust = 0.5),
      legend.position = "none",
      panel.background = element_rect(fill = "transparent", color = NA),
      plot.background  = element_rect(fill = "transparent", color = NA)
    )
}

d1 <- as.data.table(
  read_xlsx("D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/yield_effectsize.xlsx")
)

num_cols <- c("ph","n_dose","clay","soc","mat","map")
d1[, (num_cols) := lapply(.SD, as.numeric), .SDcols = num_cols]
d1[, (num_cols) := lapply(.SD, function(x){
  x[is.na(x)] <- median(x, na.rm = TRUE); x
}), .SDcols = num_cols]

d1[, crop_type := factor(crop_type)]
d1[, of_type   := factor(of_type)]

d1[, ef_sd := sqrt(vi)]
d1[, log_ef := sign(yi) * log(abs(yi) + 0.001)]

d1[, managementhuigui := trimws(as.character(managementhuigui))]

management_levels <- c(
  "ALL",
  setdiff(unique(d1$managementhuigui), "green manure")
)

ale_data_list <- list()

for (mgmt in management_levels) {
  
  cat("Processing:", mgmt, "...\n")
  
  if (mgmt == "ALL") {
    d_sub <- copy(d1)
  } else {
    d_sub <- d1[managementhuigui == mgmt]
  }
  
  if (nrow(d_sub) < 10) next
  
  predictors <- c("ph","n_dose","clay","soc","mat","map","crop_type","of_type")
  ale_vars   <- c("ph","n_dose","clay","soc","mat","map")
  
  form <- as.formula(
    paste("log_ef ~", paste(predictors, collapse = " + "), "+ -1")
  )
  
  m_sub <- tryCatch(
    lme(
      form,
      random  = ~1 | crop_type,
      weights = varFunc(~ log(ef_sd + 0.0001)),
      data    = d_sub,
      na.action = na.omit
    ),
    error = function(e) NULL
  )
  if (is.null(m_sub)) next
  
  model_data <- na.omit(d_sub[, c(predictors, "log_ef", "crop_type", "of_type"), with = FALSE])
  
  explainer <- explain(
    model = m_sub,
    data  = model_data[, predictors, with = FALSE],
    y     = model_data$log_ef,
    label = mgmt,
    verbose = FALSE,
    predict_function = function(model, newdata){
      
      newdata$crop_type <- factor(
        newdata$crop_type,
        levels = levels(model_data$crop_type)
      )
      
      newdata$of_type <- factor(
        newdata$of_type,
        levels = levels(model_data$of_type)
      )
      
      predict(model, newdata = newdata, level = 0)
    }
  )
  
  ale_list <- lapply(ale_vars, function(v){
    ad <- tryCatch(accumulated_dependency(explainer, v), error = function(e) NULL)
    if (!is.null(ad)) {
      ad$variable <- v
      as.data.table(ad)
    } else NULL
  })
  
  ale_df <- rbindlist(Filter(Negate(is.null), ale_list))
  if (nrow(ale_df) == 0) next
  
  ale_df[, x_z := as.numeric(scale(`_x_`)), by = variable]
  
  ale_data_list[[mgmt]] <- ale_df
}

for (name in names(ale_data_list)) {
  fname <- file.path(outdir, paste0("ALE_data_", gsub("[^A-Za-z0-9]", "", name), ".csv"))
  fwrite(ale_data_list[[name]], fname)
  cat("Saved ALE data for", name, "to", fname, "\n")
}























# ======================================================
# Legend only (Increased Spacing) — 18cm width
# ======================================================

library(ggplot2)
library(grid)
library(cowplot)

if(!exists("custom_colors")) {
  custom_colors <- c(
    ph     = "#1a4b79",
    n_dose = "#00739d",
    clay   = "#A90606",
    soc    = "#ffedcb",
    mat    = "#0648A9",
    map    = "#743448"
  )
}

if(!exists("outdir")) {
  outdir <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/fig2/第二部分/"
}
if(!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)

legend_df <- data.frame(
  variable = factor(
    c("ph","n_dose","clay","soc","mat","map"),
    levels = c("ph","n_dose","clay","soc","mat","map")
  )
)

p_legend <- ggplot(legend_df, aes(color = variable)) +
  geom_point(size = 3) +
  scale_color_manual(
    values = custom_colors,
    labels = c(
      ph = "pH",
      n_dose = "N Dose",
      clay = "Clay",
      soc = "SOC",
      mat = "MAT",
      map = "MAP"
    )
  ) +
  guides(color = guide_legend(nrow = 1)) +
  theme_void(base_family = "Arial") +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.key.width  = unit(1.2, "cm"),
    legend.key.height = unit(0.6, "cm"),
    legend.spacing.x  = unit(1.8, "cm"),
    legend.text = element_text(
      size = 11,
      face = "bold",
      margin = margin(r = 18)
    ),
    plot.margin = margin(0, 0, 0, 0)
  )

g_legend <- cowplot::get_legend(p_legend)

ggsave(
  filename = file.path(outdir, "Fig2_legend_18cm_fixed.png"),
  plot = g_legend,
  width = 18,
  height = 2.2,
  units = "cm",
  dpi = 600,
  bg = "transparent"
)


# ============================================================
# Precise panel layout: fixed width 18cm, adaptive height
# ============================================================

library(ggplot2)
library(cowplot)
library(magick)

work_dir <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/fig2/第二部分/"

if(!dir.exists(work_dir)) {
  stop(paste("Path not found:", work_dir))
}

target_names <- c(
  "ALE_OF",
  "ALE_CFN_60_100",
  "ALE_CFN_30_60",
  "ALE_CFN_0_30",
  "ALE_CF",
  "ALE_ALL"
)

img_files <- c()

cat("Searching images...\n")
for (name in target_names) {
  files_found <- list.files(
    path = work_dir,
    pattern = paste0("^", name, "\\.(png|jpg|jpeg|tif|tiff)$"),
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  if (length(files_found) > 0) {
    img_files <- c(img_files, files_found[1])
    cat("Found:", basename(files_found[1]), "\n")
  } else {
    warning(paste("Missing file:", name))
  }
}

if (length(img_files) < length(target_names)) {
  warning("Incomplete image set.")
}

img_info <- image_info(image_read(img_files[1]))
aspect_ratio <- img_info$height / img_info$width

target_width_cm <- 18
cols <- 2
rows <- 3

single_plot_width <- target_width_cm / cols
single_plot_height <- single_plot_width * aspect_ratio
target_height_cm <- single_plot_height * rows

cat(sprintf("\nAspect ratio: %.2f\nWidth: %.1f cm\nHeight: %.2f cm\n",
            aspect_ratio, target_width_cm, target_height_cm))

plot_list <- lapply(img_files, function(file_path) {
  img <- image_read(file_path)
  ggdraw() + draw_image(img) +
    theme(plot.margin = margin(2, 2, 2, 2))
})

combined_plot <- plot_grid(
  plotlist = plot_list,
  ncol = cols,
  nrow = rows,
  labels = "auto",
  label_size = 12,
  label_fontfamily = "Arial",
  label_fontface = "bold",
  label_colour = "black",
  hjust = -0.2,
  vjust = 1.0
)

output_file <- paste0(work_dir, "Combined_Selected_18cm.png")

ggsave(
  filename = output_file,
  plot = combined_plot,
  width = target_width_cm,
  height = target_height_cm,
  units = "cm",
  dpi = 600
)

cat("Done:", output_file, "\n")









# ============================================================
# Vertical panel (2 images): adaptive height + fixed width 18cm
# ============================================================

library(ggplot2)
library(cowplot)
library(magick)

work_dir <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/fig2/第二部分/"

if(!dir.exists(work_dir)) {
  stop(paste("Path not found:", work_dir))
}

target_names <- c(
  "Combined_Selected_18cm",
  "Fig2_legend_18cm_fixed"
)

img_files <- c()

cat("Searching images...\n")
for (name in target_names) {
  files_found <- list.files(
    path = work_dir,
    pattern = paste0("^", name, "\\.(png|jpg|jpeg|tif|tiff|pdf)$"),
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  if (length(files_found) > 0) {
    img_files <- c(img_files, files_found[1])
    cat("Found:", basename(files_found[1]), "\n")
  } else {
    warning(paste("Missing file:", name))
  }
}

if (length(img_files) < 2) stop("Two images required.")

target_width_cm <- 18

info1 <- image_info(image_read(img_files[1]))
info2 <- image_info(image_read(img_files[2]))

h1 <- target_width_cm * (info1$height / info1$width)
h2 <- target_width_cm * (info2$height / info2$width)

total_height_cm <- h1 + h2

cat(sprintf("\nH1: %.2f cm\nH2: %.2f cm\nTotal: %.2f cm\n",
            h1, h2, total_height_cm))

plot_list <- lapply(img_files, function(file_path) {
  img <- image_read(file_path)
  ggdraw() + draw_image(img) +
    theme(plot.margin = margin(2, 2, 2, 2))
})

combined_plot <- plot_grid(
  plotlist = plot_list,
  ncol = 1,
  nrow = 2,
  rel_heights = c(h1, h2),
  labels = NULL,
  label_size = 12,
  label_fontfamily = "Arial",
  label_fontface = "bold"
)

output_file <- paste0(work_dir, "ALE_attachment.png")

ggsave(
  filename = output_file,
  plot = combined_plot,
  width = target_width_cm,
  height = total_height_cm,
  units = "cm",
  dpi = 600
)

cat("Done:", output_file, "\n")