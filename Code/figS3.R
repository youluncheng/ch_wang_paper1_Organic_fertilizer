library(data.table)
library(metafor)
library(readxl)
library(ggplot2)
library(grid)

global_font <- "Arial"  
font_sizes <- list(
  base = 8,          
  axis_title_x = 10,   
  axis_text_x = 8,    
  axis_text_y = 8,    
  n_label = 8,         
  rect_label = 8,     
  plot_margin = c(0, 0, 0, 0) 
)

expected_treatments <- c("All", "OF", "CFN_60-100", "CFN_30-60", "CFN_0-30", "CF")
label_map <- c(
  "All" = "All", "OF" = "OF", 
  "CFN_60-100" = "CFN 60-100", "CFN_30-60" = "CFN 30-60", 
  "CFN_0-30" = "CFN 0-30", "CF" = "CF"
)
rect_info <- list(name = "", fill_color = "#F0F5F9", border_color = NA)

d1_path <- 'D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx'
if (!file.exists(d1_path)) stop(paste("Excel：", d1_path))
d1 <- read_xlsx(d1_path, sheet = 3)
d1 <- as.data.table(d1)

d2 <- d1[!is.na(co2t_mean) & !is.na(co2c_mean) & !is.na(replication), ]

valid_co2t <- d2[!is.na(co2t_mean) & !is.na(co2t_sd), ]
if (nrow(valid_co2t) > 0) {
  CV_co2t_bar <- mean(valid_co2t$co2t_sd / valid_co2t$co2t_mean)
  d2[is.na(co2t_sd), co2t_sd := co2t_mean * 1.25 * CV_co2t_bar]
} else {
  d2[is.na(co2t_sd), co2t_sd := 0]
}

valid_co2c <- d2[!is.na(co2c_mean) & !is.na(co2c_sd), ]
if (nrow(valid_co2c) > 0) {
  CV_co2c_bar <- mean(valid_co2c$co2c_sd / valid_co2c$co2c_mean)
  d2[is.na(co2c_sd), co2c_sd := co2c_mean * 1.25 * CV_co2c_bar]
} else {
  d2[is.na(co2c_sd), co2c_sd := 0]
}

setnames(d2, gsub('\\/', '_', gsub(' |\\(|\\)', '', colnames(d2))))
setnames(d2, tolower(colnames(d2)))

if (sum(!is.na(d2$n_dose)) > 0) {
  d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]
} else {
  d2[is.na(n_dose), n_dose := 1]
}

es <- escalc(measure="ROM", m1i=co2t_mean, sd1i=co2t_sd, n1i=replication, 
             m2i=co2c_mean, sd2i=co2c_sd, n2i=replication, data=d2)
d02 <- as.data.table(es)
d02[, id := .I]

results <- list()
for (trt in expected_treatments) {
  sub_data <- if (trt == "All") d02 else d02[management == trt]
  res <- data.table(group_original = trt, mean = NA_real_, se = NA_real_,
                    cil = NA_real_, ciu = NA_real_, n_raw = nrow(sub_data),
                    n = nrow(sub_data), has_data = FALSE)
  if (nrow(sub_data) > 1 && sum(!is.na(sub_data$yi)) > 0 && sum(!is.na(sub_data$vi)) > 0) {
    tryCatch({
      model <- rma.mv(yi, vi, data = sub_data, random = ~1|id, method = "REML", sparse = TRUE)
      res$mean <- (exp(model$b) - 1) * 100
      res$cil <- (exp(model$ci.lb) - 1) * 100
      res$ciu <- (exp(model$ci.ub) - 1) * 100
      res$se <- exp(model$b) * model$se * 100
      res$n <- model$k
      res$has_data <- TRUE
    }, error = function(e) { res$n <- res$n_raw })
  }
  results[[trt]] <- res
}
final_results <- rbindlist(results)

final_results[, label_new := label_map[group_original]]
final_results[, y_pos := .N:1]
final_results[has_data == FALSE, `:=`(cil = 0, ciu = 0)]
final_results[, effect_text := ifelse(has_data, sprintf("%.1f [%.1f, %.1f]", mean, cil, ciu), "")]
final_results[, n_text := ifelse(has_data, paste0("n=", n), "")]

rect_bounds <- data.table(
  xmin = -Inf, xmax = Inf,
  ymin = min(final_results$y_pos) - 0.5, ymax = max(final_results$y_pos) + 0.5,
  fill = rect_info$fill_color, label = rect_info$name
)

final_plot <- ggplot(final_results, aes(y = y_pos)) +
  geom_rect(data = rect_bounds, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill),
            inherit.aes = FALSE, alpha = 0.7, color = rect_info$border_color) +
  scale_fill_identity() +
  geom_segment(data = rect_bounds, aes(x = 0, xend = 0, y = ymin, yend = ymax),
               inherit.aes = FALSE, linetype = "dashed", color = "grey50", linewidth = 0.6) +
  geom_errorbarh(aes(xmin = cil, xmax = ciu, color = "#660033"),
                 height = 0.15, linewidth = ifelse(final_results$has_data, 0.8, 0)) +
  geom_point(aes(x = mean, color = "#660033"),
             size = ifelse(final_results$has_data, 2, 0), fill = "white", shape = 21) +
  scale_color_identity() +
  scale_y_continuous(expand = expansion(mult = c(0, 0)), breaks = final_results$y_pos, labels = final_results$label_new) +
  geom_text(aes(x = -95, label = n_text), color = "black", size = font_sizes$n_label / .pt,
            hjust = 0, fontface = "plain", family = global_font) +
  geom_text(aes(x = 295, label = effect_text), color = "black", size = font_sizes$n_label / .pt,
            hjust = 1, fontface = "plain", family = global_font) +
  annotation_custom(
    grob = textGrob(label = "Effect Size of CO₂ (%)", 
                    gp = gpar(fontsize = font_sizes$axis_title_x, fontface = "bold", fontfamily = global_font, col = "black")),
    xmin = 100, xmax = 100, ymin = max(final_results$y_pos) + 0.6, ymax = max(final_results$y_pos) + 1.2
  ) +
  labs(x = NULL, y = NULL) +
  coord_cartesian(xlim = c(-100, 310), ylim = c(min(final_results$y_pos) - 0.5, max(final_results$y_pos) + 1.5)) +
  scale_x_continuous(breaks = seq(-100, 300, 100), labels = seq(-100, 300, 100)) +
  theme_minimal(base_size = font_sizes$base, base_family = global_font) +
  theme(
    panel.border = element_blank(), panel.grid = element_blank(),
    axis.text.x = element_text(color = "black", size = font_sizes$axis_text_x, face = "bold", family = global_font),
    axis.text.y = element_text(color = "black", size = font_sizes$axis_text_y, face = "bold", family = global_font),
    plot.margin = margin(font_sizes$plot_margin)
  )

save_dir <- "D:/BaiduNetdiskDownload/paper1"
if (!dir.exists(save_dir)) dir.create(save_dir, recursive = TRUE)

ggsave(
  filename = file.path(save_dir, "co2_forest_plot_Arial.png"),
  plot = final_plot,
  width = 9,       
  height = 9,     
  units = "cm",    
  dpi = 600,
  device = "png"
)

fwrite(final_results, file = file.path(save_dir, "co2_meta_results.csv"), sep = ",", bom = TRUE)

message("")












library(data.table)
library(metafor)
library(readxl)
library(ggplot2)
library(grid)  

global_font <- "Arial"  
font_sizes <- list(
  base = 8,           
  axis_title_x = 10, 
  axis_text_x = 8,    
  axis_text_y = 8,    
  n_label = 8,        
  rect_label = 8,    
  plot_margin = c(0, 0, 0, 0) 
)

expected_treatments <- c("All", "OF", "CFN_60-100", "CFN_30-60", "CFN_0-30", "CF")
label_map <- c(
  "All" = "All", "OF" = "OF", 
  "CFN_60-100" = "CFN 60-100", "CFN_30-60" = "CFN 30-60", 
  "CFN_0-30" = "CFN 0-30", "CF" = "CF"
)
rect_info <- list(name = "", fill_color = "#F0F5F9", border_color = NA)

d1_path <- 'D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx'
if (!file.exists(d1_path)) stop(paste("：", d1_path))
d1 <- read_xlsx(d1_path, sheet = 3)
d1 <- as.data.table(d1)

d2 <- d1[!is.na(n2ot_mean) & !is.na(n2oc_mean) & !is.na(replication), ]

valid_n2ot <- d2[!is.na(n2ot_mean) & !is.na(n2ot_sd), ]
if (nrow(valid_n2ot) > 0) {
  CV_n2ot_bar <- mean(valid_n2ot$n2ot_sd / valid_n2ot$n2ot_mean)
  d2[is.na(n2ot_sd), n2ot_sd := n2ot_mean * 1.25 * CV_n2ot_bar]
} else {
  d2[is.na(n2ot_sd), n2ot_sd := 0]
}

valid_n2oc <- d2[!is.na(n2oc_mean) & !is.na(n2oc_sd), ]
if (nrow(valid_n2oc) > 0) {
  CV_n2oc_bar <- mean(valid_n2oc$n2oc_sd / valid_n2oc$n2oc_mean)
  d2[is.na(n2oc_sd), n2oc_sd := n2oc_mean * 1.25 * CV_n2oc_bar]
} else {
  d2[is.na(n2oc_sd), n2oc_sd := 0]
}

setnames(d2, gsub('\\/', '_', gsub(' |\\(|\\)', '', colnames(d2))))
setnames(d2, tolower(colnames(d2)))

if (sum(!is.na(d2$n_dose)) > 0) {
  d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]
} else {
  d2[is.na(n_dose), n_dose := 1]
}

es_raw <- escalc(measure = "ROM", m1i = n2ot_mean, sd1i = n2ot_sd, n1i = replication,
                 m2i = n2oc_mean, sd2i = n2oc_sd, n2i = replication, data = d2)
es_dt <- as.data.table(es_raw)

manual_log <- rep(NA_real_, nrow(d2))
valid_pos <- which(d2$n2ot_mean > 0 & d2$n2oc_mean > 0)
if (length(valid_pos) > 0) {
  manual_log[valid_pos] <- log(d2$n2ot_mean[valid_pos] / d2$n2oc_mean[valid_pos])
}
manual_sign <- sign(d2$n2ot_mean - d2$n2oc_mean)

mismatch_idx <- which(sign(es_dt$yi) != manual_sign & !is.na(manual_sign))
if (length(mismatch_idx) > 0) {
  es_dt$yi[mismatch_idx] <- abs(es_dt$yi[mismatch_idx]) * manual_sign[mismatch_idx]
}
d02 <- es_dt
d02[, id := .I]

results <- list()
for (trt in expected_treatments) {
  sub_data <- if (trt == "All") d02 else d02[management == trt]
  res <- data.table(group_original = trt, mean = NA_real_, se = NA_real_,
                    cil = NA_real_, ciu = NA_real_, n = nrow(sub_data), has_data = FALSE)
  if (nrow(sub_data) > 1 && sum(!is.na(sub_data$yi)) > 0 && sum(!is.na(sub_data$vi)) > 0) {
    tryCatch({
      model <- rma.mv(yi, vi, data = sub_data, random = ~1|id, method = "REML", sparse = TRUE)
      res$mean <- (exp(model$b) - 1) * 100
      res$cil <- (exp(model$ci.lb) - 1) * 100
      res$ciu <- (exp(model$ci.ub) - 1) * 100
      res$n <- model$k
      res$has_data <- TRUE
    }, error = function(e) { })
  }
  results[[trt]] <- res
}
final_results <- rbindlist(results)

# -------------------------
final_results[, label_new := label_map[group_original]]
final_results[, y_pos := .N:1]
final_results[has_data == FALSE, `:=`(cil = 0, ciu = 0)]
final_results[, effect_text := ifelse(has_data, sprintf("%.1f [%.1f, %.1f]", mean, cil, ciu), "")]
final_results[, n_text := ifelse(has_data, paste0("n=", n), "")]

rect_bounds <- data.table(xmin = -Inf, xmax = Inf,
                          ymin = min(final_results$y_pos) - 0.5, ymax = max(final_results$y_pos) + 0.5,
                          fill = rect_info$fill_color)

# -------------------------
final_plot <- ggplot(final_results, aes(y = y_pos)) +
  geom_rect(data = rect_bounds, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill),
            inherit.aes = FALSE, alpha = 0.7) +
  scale_fill_identity() +
  geom_segment(data = rect_bounds, aes(x = 0, xend = 0, y = ymin, yend = ymax),
               inherit.aes = FALSE, linetype = "dashed", color = "grey50", linewidth = 0.6) +
  geom_errorbarh(aes(xmin = cil, xmax = ciu, color = "#660033"),
                 height = 0.15, linewidth = ifelse(final_results$has_data, 0.8, 0)) +
  geom_point(aes(x = mean, color = "#660033"),
             size = ifelse(final_results$has_data, 2, 0), fill = "white", shape = 21) +
  scale_color_identity() +
  scale_y_continuous(expand = expansion(mult = c(0, 0)), breaks = final_results$y_pos, labels = final_results$label_new) +
  geom_text(aes(x = -195, label = n_text), color = "black", size = font_sizes$n_label / .pt,
            hjust = 0, fontface = "plain", family = global_font) +
  geom_text(aes(x = 295, label = effect_text), color = "black", size = font_sizes$n_label / .pt,
            hjust = 1, fontface = "plain", family = global_font) +
  annotation_custom(
    grob = textGrob(label = "Effect Size of N₂O (%)", 
                    gp = gpar(fontsize = font_sizes$axis_title_x, fontface = "bold", fontfamily = global_font, col = "black")),
    xmin = 50, xmax = 50, ymin = max(final_results$y_pos) + 0.6, ymax = max(final_results$y_pos) + 1.2
  ) +
  labs(x = NULL, y = NULL) +
  coord_cartesian(xlim = c(-200, 310), ylim = c(min(final_results$y_pos) - 0.5, max(final_results$y_pos) + 1.5)) +
  scale_x_continuous(breaks = seq(-200, 300, 100), labels = seq(-200, 300, 100)) +
  theme_minimal(base_size = font_sizes$base, base_family = global_font) +
  theme(
    panel.border = element_blank(), panel.grid = element_blank(),
    axis.text.x = element_text(color = "black", size = font_sizes$axis_text_x, face = "bold", family = global_font),
    axis.text.y = element_text(color = "black", size = font_sizes$axis_text_y, face = "bold", family = global_font),
    plot.margin = margin(font_sizes$plot_margin)
  )

save_dir <- "D:/BaiduNetdiskDownload/paper1"
if (!dir.exists(save_dir)) dir.create(save_dir, recursive = TRUE)

ggsave(
  filename = file.path(save_dir, "n2o_forest_plot_Arial.png"),
  plot = final_plot,
  width = 9,      
  height = 9,    
  units = "cm", 
  dpi = 600,
  device = "png"
)

fwrite(final_results, file = file.path(save_dir, "n2o_meta_results.csv"), sep = ",", bom = TRUE)
message("N2O ")


















library(data.table)
library(metafor)
library(readxl)
library(ggplot2)
library(grid)  

global_font <- "Arial"  
font_sizes <- list(
  base = 8,           
  axis_title_x = 10,   
  axis_text_x = 8,   
  axis_text_y = 8,   
  n_label = 8,         
  rect_label = 8,     
  plot_margin = c(0, 0, 0, 0) 
)

expected_treatments <- c("All", "OF", "CFN_60-100", "CFN_30-60", "CFN_0-30", "CF")
label_map <- c(
  "All" = "All", "OF" = "OF",
  "CFN_60-100" = "CFN 60-100", "CFN_30-60" = "CFN 30-60",
  "CFN_0-30" = "CFN 0-30", "CF" = "CF"
)
rect_info <- list(name = "", fill_color = "#F0F5F9", border_color = NA)

d1_path <- 'D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx'
if (!file.exists(d1_path)) stop(paste("Excel文件不存在：", d1_path))

d1 <- read_xlsx(d1_path, sheet = 3)
d1 <- as.data.table(d1)

d2 <- d1[!is.na(ch4t_mean) & !is.na(ch4c_mean) & !is.na(replication), ]

valid_ch4t <- d2[!is.na(ch4t_mean) & !is.na(ch4t_sd), ]
if (nrow(valid_ch4t) > 0) {
  CV_ch4t_bar <- mean(valid_ch4t$ch4t_sd / valid_ch4t$ch4t_mean)
  d2[is.na(ch4t_sd), ch4t_sd := ch4t_mean * 1.25 * CV_ch4t_bar]
} else {
  d2[is.na(ch4t_sd), ch4t_sd := 0]
}

valid_ch4c <- d2[!is.na(ch4c_mean) & !is.na(ch4c_sd), ]
if (nrow(valid_ch4c) > 0) {
  CV_ch4c_bar <- mean(valid_ch4c$ch4c_sd / valid_ch4c$ch4c_mean)
  d2[is.na(ch4c_sd), ch4c_sd := ch4c_mean * 1.25 * CV_ch4c_bar]
} else {
  d2[is.na(ch4c_sd), ch4c_sd := 0]
}

setnames(d2, gsub('\\/', '_', gsub(' |\\(|\\)', '', colnames(d2))))
setnames(d2, tolower(colnames(d2)))

eps <- 1e-6
d2[, ch4t_sd := abs(ch4t_sd)]
d2[, ch4c_sd := abs(ch4c_sd)]
d2[ch4t_sd <= 0, ch4t_sd := eps]
d2[ch4c_sd <= 0, ch4c_sd := eps]

sign_correction <- ifelse((d2$ch4t_mean < 0) & (d2$ch4c_mean < 0), -1, 1)

es <- escalc(measure = "ROM",
             m1i = abs(ch4t_mean), sd1i = ch4t_sd, n1i = replication,
             m2i = abs(ch4c_mean), sd2i = ch4c_sd, n2i = replication,
             data = d2)
es$yi <- es$yi * sign_correction
d02 <- as.data.table(es)
d02[, id := .I]

results <- list()
for (trt in expected_treatments) {
  sub_data <- if (trt == "All") d02 else d02[management == trt]
  res <- data.table(group_original = trt, mean = NA_real_, se = NA_real_,
                    cil = NA_real_, ciu = NA_real_, n = nrow(sub_data), has_data = FALSE)
  if (nrow(sub_data) > 1 && sum(!is.na(sub_data$yi)) > 0 && sum(!is.na(sub_data$vi)) > 0) {
    tryCatch({
      model <- rma.mv(yi, vi, data = sub_data, random = ~1|id, method = "REML", sparse = TRUE)
      res$mean <- (exp(model$b) - 1) * 100
      res$cil <- (exp(model$ci.lb) - 1) * 100
      res$ciu <- (exp(model$ci.ub) - 1) * 100
      res$n <- model$k
      res$has_data <- TRUE
    }, error = function(e) { })
  }
  results[[trt]] <- res
}
final_results <- rbindlist(results)

final_results[, label_new := label_map[group_original]]
final_results[, y_pos := .N:1]
final_results[has_data == FALSE, `:=`(cil = 0, ciu = 0)]
final_results[, effect_text := ifelse(has_data, sprintf("%.1f [%.1f, %.1f]", mean, cil, ciu), "")]
final_results[, n_text := ifelse(has_data, paste0("n=", n), "")]

rect_bounds <- data.table(xmin = -Inf, xmax = Inf,
                          ymin = min(final_results$y_pos) - 0.5, ymax = max(final_results$y_pos) + 0.5,
                          fill = rect_info$fill_color)

final_plot <- ggplot(final_results, aes(y = y_pos)) +
  geom_rect(data = rect_bounds, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill),
            inherit.aes = FALSE, alpha = 0.7) +
  scale_fill_identity() +
  geom_segment(data = rect_bounds, aes(x = 0, xend = 0, y = ymin, yend = ymax),
               inherit.aes = FALSE, linetype = "dashed", color = "grey50", linewidth = 0.6) +
  geom_errorbarh(aes(xmin = cil, xmax = ciu, color = "#660033"),
                 height = 0.15, linewidth = ifelse(final_results$has_data, 0.8, 0)) +
  geom_point(aes(x = mean, color = "#660033"),
             size = ifelse(final_results$has_data, 2, 0), fill = "white", shape = 21) +
  scale_color_identity() +
  scale_y_continuous(expand = expansion(mult = c(0, 0)), breaks = final_results$y_pos, labels = final_results$label_new) +
  geom_text(aes(x = -195, label = n_text), color = "black", size = font_sizes$n_label / .pt,
            hjust = 0, fontface = "plain", family = global_font) +
  geom_text(aes(x = 460, label = effect_text), color = "black", size = font_sizes$n_label / .pt,
            hjust = 1, fontface = "plain", family = global_font) +
  annotation_custom(
    grob = textGrob(label = "Effect Size of CH₄ (%)", 
                    gp = gpar(fontsize = font_sizes$axis_title_x, fontface = "bold", fontfamily = global_font, col = "black")),
    xmin = 150, xmax = 150, ymin = max(final_results$y_pos) + 0.6, ymax = max(final_results$y_pos) + 1.2
  ) +
  labs(x = NULL, y = NULL) +
  coord_cartesian(xlim = c(-200, 510), ylim = c(min(final_results$y_pos) - 0.5, max(final_results$y_pos) + 1.5)) +
  scale_x_continuous(breaks = seq(-200, 500, 200), labels = seq(-200, 500, 200)) +
  theme_minimal(base_size = font_sizes$base, base_family = global_font) +
  theme(
    panel.border = element_blank(), panel.grid = element_blank(),
    axis.text.x = element_text(color = "black", size = font_sizes$axis_text_x, face = "bold", family = global_font),
    axis.text.y = element_text(color = "black", size = font_sizes$axis_text_y, face = "bold", family = global_font),
    plot.margin = margin(font_sizes$plot_margin)
  )

save_dir <- "D:/BaiduNetdiskDownload/paper1"
if (!dir.exists(save_dir)) dir.create(save_dir, recursive = TRUE)

ggsave(
  filename = file.path(save_dir, "ch4_forest_plot_Arial.png"),
  plot = final_plot,
  width = 9,      
  height = 9,    
  units = "cm", 
  dpi = 600,
  device = "png"
)

fwrite(final_results, file = file.path(save_dir, "ch4_meta_results.csv"), sep = ",", bom = TRUE)
message("CH4")










library(data.table)
library(metafor)
library(readxl)
library(ggplot2)
library(grid)
library(janitor)

global_font <- "Arial"  
font_sizes <- list(
  base = 8,          
  axis_title_x = 10, 
  axis_text_x = 8,    
  axis_text_y = 8,   
  n_label = 8,         
  rect_label = 8,     
  plot_margin = c(0, 0, 0, 0) 
)

d1_path <- "D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx"
d1 <- read_xlsx(d1_path, sheet = 3)
d1 <- as.data.table(d1)
d1 <- clean_names(d1)

GWP_CH4 <- 28
GWP_N2O <- 265
GWP_CO2 <- 1

avg_stats <- d1[, .(
  ch4t_mean = mean(ch4t_mean, na.rm = TRUE), ch4t_sd = mean(ch4t_sd, na.rm = TRUE),
  ch4c_mean = mean(ch4c_mean, na.rm = TRUE), ch4c_sd = mean(ch4c_sd, na.rm = TRUE),
  n2ot_mean = mean(n2ot_mean, na.rm = TRUE), n2ot_sd = mean(n2ot_sd, na.rm = TRUE),
  n2oc_mean = mean(n2oc_mean, na.rm = TRUE), n2oc_sd = mean(n2oc_sd, na.rm = TRUE),
  co2t_mean = mean(co2t_mean, na.rm = TRUE), co2t_sd = mean(co2t_sd, na.rm = TRUE),
  co2c_mean = mean(co2c_mean, na.rm = TRUE), co2c_sd = mean(co2c_sd, na.rm = TRUE)
), by = management]

avg_stats[, `:=`(
  co2eq_t = ch4t_mean * GWP_CH4 + n2ot_mean * GWP_N2O + co2t_mean * GWP_CO2,
  co2eq_c = ch4c_mean * GWP_CH4 + n2oc_mean * GWP_N2O + co2c_mean * GWP_CO2,
  co2eq_t_sd = sqrt((ch4t_sd * GWP_CH4)^2 + (n2ot_sd * GWP_N2O)^2 + (co2t_sd * GWP_CO2)^2),
  co2eq_c_sd = sqrt((ch4c_sd * GWP_CH4)^2 + (n2oc_sd * GWP_N2O)^2 + (co2c_sd * GWP_CO2)^2)
)]

avg_stats_final <- avg_stats[!is.na(co2eq_t) & !is.na(co2eq_c) & !is.na(co2eq_t_sd) & !is.na(co2eq_c_sd)]

es_mgmt <- escalc(measure = "ROM", 
                  m1i = avg_stats_final$co2eq_t, 
                  sd1i = avg_stats_final$co2eq_t_sd, 
                  n1i = rep(1, nrow(avg_stats_final)),
                  m2i = avg_stats_final$co2eq_c, 
                  sd2i = avg_stats_final$co2eq_c_sd, 
                  n2i = rep(1, nrow(avg_stats_final)))

d2 <- as.data.table(es_mgmt)
d2[, `:=`(management = avg_stats_final$management, 
          ROM_percent = yi * 100, 
          ROM_se = sqrt(vi) * 100)]

all_stats <- d1[, .(
  ch4t_mean = mean(ch4t_mean, na.rm = T), ch4t_sd = mean(ch4t_sd, na.rm = T),
  ch4c_mean = mean(ch4c_mean, na.rm = T), ch4c_sd = mean(ch4c_sd, na.rm = T),
  n2ot_mean = mean(n2ot_mean, na.rm = T), n2ot_sd = mean(n2ot_sd, na.rm = T),
  n2oc_mean = mean(n2oc_mean, na.rm = T), n2oc_sd = mean(n2oc_sd, na.rm = T),
  co2t_mean = mean(co2t_mean, na.rm = T), co2t_sd = mean(co2t_sd, na.rm = T),
  co2c_mean = mean(co2c_mean, na.rm = T), co2c_sd = mean(co2c_sd, na.rm = T)
)]
all_stats[, `:=`(
  co2eq_t = ch4t_mean * GWP_CH4 + n2ot_mean * GWP_N2O + co2t_mean * GWP_CO2,
  co2eq_c = ch4c_mean * GWP_CH4 + n2oc_mean * GWP_N2O + co2c_mean * GWP_CO2,
  co2eq_t_sd = sqrt((ch4t_sd * GWP_CH4)^2 + (n2ot_sd * GWP_N2O)^2 + (co2t_sd * GWP_CO2)^2),
  co2eq_c_sd = sqrt((ch4c_sd * GWP_CH4)^2 + (n2oc_sd * GWP_N2O)^2 + (co2c_sd * GWP_CO2)^2)
)]
all_es <- escalc(measure = "ROM", m1i = all_stats$co2eq_t, sd1i = all_stats$co2eq_t_sd, n1i = 1,
                 m2i = all_stats$co2eq_c, sd2i = all_stats$co2eq_c_sd, n2i = 1)
all_row <- data.table(management = "All", ROM_percent = all_es$yi * 100, ROM_se = sqrt(all_es$vi) * 100)
d2 <- rbind(d2, all_row, fill = TRUE)

expected_treatments <- c("OF", "CFN_60-100", "CFN_30-60", "CFN_0-30", "CF", "All")
label_map <- c("OF"="OF", "CFN_60-100"="CFN 60-100", "CFN_30-60"="CFN 30-60", 
               "CFN_0-30"="CFN 0-30", "CF"="CF", "All"="All")
custom_order <- c("CF", "CFN_0-30", "CFN_30-60", "CFN_60-100", "OF", "All")

plot_data <- merge(data.table(management = expected_treatments), d2, by = "management", all.x = TRUE)
plot_data[, `:=`(management_label = label_map[management], y_pos = match(management, custom_order))]
plot_data_has <- plot_data[!is.na(ROM_percent)]
plot_data_has[, effect_text := sprintf("%.1f [%.1f, %.1f]", ROM_percent, ROM_percent - 1.96*ROM_se, ROM_percent + 1.96*ROM_se)]

rect_bounds <- data.table(
  xmin = -Inf, 
  xmax = Inf, 
  ymin = min(plot_data$y_pos) - 0.5, 
  ymax = max(plot_data$y_pos) + 0.5
)

final_plot <- ggplot(plot_data, aes(y = y_pos)) +

  geom_rect(data = rect_bounds, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            inherit.aes = FALSE, fill = "#F0F5F9") +
  
  geom_segment(aes(x = 0, xend = 0, y = rect_bounds$ymin, yend = rect_bounds$ymax),
               linetype = "dashed", color = "grey50", linewidth = 0.6) +
  
  geom_errorbarh(data = plot_data_has, aes(xmin = ROM_percent - 1.96 * ROM_se, xmax = ROM_percent + 1.96 * ROM_se),
                 height = 0.15, linewidth = 0.8, color = "#660033") +
  
  geom_point(data = plot_data_has, aes(x = ROM_percent), size = 2, shape = 21, fill = "white", color = "#660033") +
  
  geom_text(data = plot_data_has, aes(x = 185, label = effect_text), 
            hjust = 1, size = font_sizes$n_label / .pt, family = global_font) +
  
  annotation_custom(
    grob = textGrob(label = "Effect Size of CO2-eq (%)", 
                    gp = gpar(fontsize = font_sizes$axis_title_x, fontface = "bold", fontfamily = global_font)),
    xmin = 50, xmax = 50, 
    ymin = max(plot_data$y_pos) + 0.6, 
    ymax = max(plot_data$y_pos) + 1.2
  ) +
  
  scale_y_continuous(expand = expansion(mult = c(0, 0)), 
                     breaks = plot_data$y_pos, 
                     labels = plot_data$management_label) +
  
  coord_cartesian(xlim = c(-100, 200), 
                  ylim = c(min(plot_data$y_pos) - 0.5, max(plot_data$y_pos) + 1.5)) +
  
  scale_x_continuous(breaks = seq(-100, 200, 100)) +
  
  theme_minimal(base_family = global_font, base_size = font_sizes$base) +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(color = "black", face = "bold", size = font_sizes$axis_text_x),
    axis.text.y = element_text(color = "black", face = "bold", size = font_sizes$axis_text_y),
    axis.title = element_blank(),
    plot.margin = margin(font_sizes$plot_margin)
  )

save_dir <- "D:/BaiduNetdiskDownload/paper1"
if (!dir.exists(save_dir)) dir.create(save_dir, recursive = TRUE)

ggsave(filename = file.path(save_dir, "co2eq_forest_plot_Arial.png"),
       plot = final_plot, width = 9, height = 9, units = "cm", dpi = 600)

message("")
















library(magick)

# 1. 设置路径与读取图片
path_co2   <- "D:/BaiduNetdiskDownload/paper1/co2_forest_plot_Arial.png"
path_n2o   <- "D:/BaiduNetdiskDownload/paper1/n2o_forest_plot_Arial.png"
path_ch4   <- "D:/BaiduNetdiskDownload/paper1/ch4_forest_plot_Arial.png"
path_co2eq <- "D:/BaiduNetdiskDownload/paper1/co2eq_forest_plot_Arial.png"

img_co2   <- image_read(path_co2)
img_n2o   <- image_read(path_n2o)
img_ch4   <- image_read(path_ch4)
img_co2eq <- image_read(path_co2eq)

# 2. 定义标签字号参数 (在这里直接改数字即可)
target_pt <- 12      # 您想要的磅值
image_dpi <- 600     # 原图的分辨率

# 自动计算逻辑高度 (像素)
calc_size <- (image_dpi / 72) * target_pt

# 3. 标注函数
add_label <- function(img, label) {
  image_annotate(img, label, 
                 size = calc_size,   # 自动应用换算结果
                 font = "Arial", 
                 weight = 700, 
                 location = "+40+40", 
                 color = "black")
}

# 4. 执行标注与拼接
img_a <- add_label(img_co2, "a")
img_b <- add_label(img_n2o, "b")
img_c <- add_label(img_ch4, "c")
img_d <- add_label(img_co2eq, "d")

top_row    <- image_append(c(img_a, img_b))
bottom_row <- image_append(c(img_c, img_d))
final_img  <- image_append(c(top_row, bottom_row), stack = TRUE)

# 5. 保存结果
save_path <- "D:/BaiduNetdiskDownload/paper1/Combined_Forest_Final.png"
image_write(final_img, path = save_path, format = "png")

message("拼接完成！已自动将 ", target_pt, "pt 转换为像素并保存。")