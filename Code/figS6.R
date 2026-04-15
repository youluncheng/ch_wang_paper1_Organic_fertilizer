# ============================================================
# Final optimized version: data processing -> outlier removal -> custom titles -> fixed-size stitching
# ============================================================

rm(list = ls())

raw_data_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx"
outdir <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/fig2/第二部分/Pred_vs_Obs_Renamed/"
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

single_w <- 9
single_h <- 7
dpi_value <- 600
point_color <- "#457B9D"

size_axis_title <- 8
size_axis_text  <- 8
size_plot_title <- 8
size_R2_text    <- 3.5

custom_titles <- c(
  "OF"         = "OF",
  "CFN_60_100" = "CFN 60-100",
  "CFN_30_60"  = "CFN 30-60",
  "CFN_0_30"   = "CFN 0-30",
  "CF"         = "CF",
  "ALL"        = "ALL"
)

library(data.table)
library(readxl)
library(metafor)
library(nlme)
library(ggplot2)
library(DALEX)
library(auditor)
library(grid)
library(cowplot)
library(magick)

theme_nature <- function(base_family = "Arial") {
  theme_bw(base_family = base_family) %+replace%
    theme(
      panel.border = element_blank(),
      panel.grid = element_blank(),
      axis.line = element_line(color = "black", linewidth = 0.5),
      axis.ticks = element_line(color = "black", linewidth = 0.4),
      axis.text = element_text(color = "black", size = size_axis_text, family = "Arial"),
      axis.title = element_text(face = "bold", size = size_axis_title, family = "Arial"),
      plot.title = element_text(
        hjust = 0.5, face = "bold", size = size_plot_title,
        margin = margin(b = 4)
      ),
      plot.margin = margin(1, 1, 1, 1, unit = "pt"),
      legend.position = "none",
      panel.background = element_rect(fill = "transparent", color = NA),
      plot.background  = element_rect(fill = "transparent", color = NA)
    )
}

cat("\nStep 1\n")
if(!file.exists(raw_data_path)) stop("File not found")

d1 <- as.data.table(read_xlsx(raw_data_path, sheet = 3))
d1 <- d1[!is.na(yieldt_mean) & !is.na(yieldc_mean)]

CVt <- mean(d1$yieldt_sd / d1$yieldt_mean, na.rm = TRUE)
d1[is.na(yieldt_sd), yieldt_sd := yieldt_mean * 1.25 * CVt]
CVc <- mean(d1$yieldc_sd / d1$yieldc_mean, na.rm = TRUE)
d1[is.na(yieldc_sd), yieldc_sd := yieldc_mean * 1.25 * CVc]

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))
d1[is.na(n_dose), n_dose := median(d1$n_dose, na.rm = TRUE)]

es <- escalc(
  measure = "ROM",
  m1i = yieldt_mean,
  sd1i = yieldt_sd,
  n1i = replication,
  m2i = yieldc_mean,
  sd2i = yieldc_sd,
  n2i = replication,
  data = d1
)

d_data <- as.data.table(es)

num_cols <- c("mat", "map", "bd", "tn", "soc", "ph", "clay", "n_dose")
valid_cols <- intersect(num_cols, names(d_data))

d_data[, (valid_cols) := lapply(.SD, function(x) as.numeric(as.character(x))), .SDcols = valid_cols]
d_data[, (valid_cols) := lapply(.SD, function(x) { x[is.na(x)] <- median(x, na.rm = TRUE); x }), .SDcols = valid_cols]

cat_cols <- c("crop_type", "of_type")
d_data[, (cat_cols) := lapply(.SD, factor), .SDcols = cat_cols]

if("managementhuigui" %in% names(d_data)) {
  d_data[, managementhuigui := trimws(as.character(managementhuigui))]
  d_data[, managementhuigui := factor(managementhuigui)]
}

d_data[, ef_sd := sqrt(vi)]
d_data[, log_ef := yi]

mean_ef <- mean(d_data$log_ef, na.rm=TRUE)
sd_ef <- sd(d_data$log_ef, na.rm=TRUE)

d_data <- d_data[
  log_ef <= (mean_ef + 3*sd_ef) &
    log_ef >= (mean_ef - 3*sd_ef)
]

cat("\nStep 2\n")

mgmt_levels <- c(
  "ALL",
  setdiff(unique(na.omit(as.character(d_data$managementhuigui))), "green manure")
)

predictors <- c("ph", "n_dose", "clay", "soc", "mat", "map", "crop_type", "of_type")

for(mgmt in mgmt_levels){
  
  if(mgmt == "ALL") {
    d_sub <- d_data
    lbl <- custom_titles["ALL"]
  } else {
    d_sub <- d_data[managementhuigui == mgmt]
    lbl <- custom_titles[as.character(mgmt)]
    if(is.na(lbl)) lbl <- mgmt
  }
  
  if(nrow(d_sub) < 10) next
  
  form <- as.formula(paste("log_ef ~", paste(predictors, collapse = " + "), "+ -1"))
  
  m_sub <- tryCatch({
    lme(form,
        random = ~1|crop_type,
        weights = varFunc(~log(ef_sd+0.0001)),
        data = d_sub,
        na.action = na.omit)
  }, error = function(e) NULL)
  
  if(is.null(m_sub)) next
  
  explainer <- tryCatch({
    DALEX::explain(
      m_sub,
      data = d_sub[, ..predictors],
      y = d_sub$log_ef,
      label = lbl,
      verbose = FALSE
    )
  }, error = function(e) NULL)
  
  if(is.null(explainer)) next
  
  resids <- auditor::model_residual(explainer)
  pd <- data.table(Obs = resids$`_y_`, Pred = resids$`_y_hat_`)
  
  rmse <- sqrt(mean((pd$Obs - pd$Pred)^2))
  r2 <- cor(pd$Obs, pd$Pred)^2
  lims <- range(c(pd$Obs, pd$Pred), na.rm=TRUE)
  
  safe_name <- gsub("[^A-Za-z0-9_-]", "_", mgmt)
  
  p <- ggplot(pd, aes(x=Obs, y=Pred)) +
    geom_abline(slope=1, intercept=0, linetype="dashed", color="grey50", linewidth=0.8) +
    geom_point(color=point_color, alpha=0.6, size=2.5, stroke=0) +
    geom_smooth(method="lm", se=FALSE, color="#E63946", linewidth=1.2) +
    annotate("text",
             x=lims[1], y=lims[2],
             label=paste0("R² = ", sprintf("%.2f", r2),
                          "\nRMSE = ", sprintf("%.3f", rmse)),
             hjust=0, vjust=1,
             size=size_R2_text,
             family="Arial",
             fontface="bold") +
    scale_x_continuous(limits=lims) +
    scale_y_continuous(limits=lims) +
    coord_fixed(ratio=1) +
    labs(
      title=lbl,
      x="Observed Effect Size (lnRR)",
      y="Predicted Effect Size (lnRR)"
    ) +
    theme_nature()
  
  ggsave(
    filename=file.path(outdir, paste0("1to1_Plot_", safe_name, ".png")),
    plot=p,
    width=single_w,
    height=single_h,
    units="cm",
    dpi=dpi_value,
    bg="transparent"
  )
}

cat("\nStep 3\n")

target_files <- c(
  "1to1_Plot_OF.png",
  "1to1_Plot_CFN_60_100.png",
  "1to1_Plot_CFN_30_60.png",
  "1to1_Plot_CFN_0_30.png",
  "1to1_Plot_CF.png",
  "1to1_Plot_ALL.png"
)

img_list <- list()

for(f in target_files){
  p_path <- file.path(outdir, f)
  if(file.exists(p_path)) {
    img_list[[length(img_list)+1]] <-
      ggdraw() + draw_image(image_read(p_path)) +
      theme(plot.margin=margin(0,0,0,0))
  } else {
    img_list[[length(img_list)+1]] <- ggdraw()
  }
}

cols <- 2
rows <- 3

final_total_width  <- single_w * cols
final_total_height <- single_h * rows

combined <- plot_grid(
  plotlist = img_list,
  ncol = cols,
  nrow = rows,
  labels = "auto",
  label_size = 12,
  label_fontfamily = "Arial",
  label_fontface = "bold",
  hjust = -0.3,
  vjust = 1.1,
  rel_widths = rep(1, cols),
  rel_heights = rep(1, rows)
)

out_file <- file.path(outdir, "Combined_1to1_Final_Renamed.png")

ggsave(
  filename = out_file,
  plot = combined,
  width = final_total_width,
  height = final_total_height,
  units = "cm",
  dpi = dpi_value
)

cat("\nStep 4\n")

info <- image_info(image_read(out_file))
real_w <- info$width / dpi_value * 2.54
real_h <- info$height / dpi_value * 2.54

cat(sprintf("Width: %.2f cm | Height: %.2f cm\n", real_w, real_h))