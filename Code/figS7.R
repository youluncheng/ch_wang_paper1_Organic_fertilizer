# ----------------------------------------------------------
# cn - three crops + overall trend comparison
# ----------------------------------------------------------
library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

x_physical_width <- unit(4, "in")
y_physical_height <- unit(3.5, "in")

path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  if(nrow(df) > 8){
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  }
  
  r2_values <- sapply(models, function(m){
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  list(
    pred = pred_obj[,1],
    lwr = pred_obj[,2],
    upr = pred_obj[,3]
  )
}

all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(cnt_mean) & !is.na(cnc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$cnt_sd / d_sub$cnt_mean, na.rm=TRUE)
  d_sub[is.na(cnt_sd), cnt_sd := cnt_mean * 1.25 * cvt]
  cvc <- mean(d_sub$cnc_sd / d_sub$cnc_mean, na.rm=TRUE)
  d_sub[is.na(cnc_sd), cnc_sd := cnc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=cnt_mean, sd1i=cnt_sd, n1i=replication,
    m2i=cnc_mean, sd2i=cnc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T), max(plotdat$replacement, na.rm=T), length.out = 200)
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

d_all <- d1[!is.na(cnt_mean) & !is.na(cnc_mean)]
cvt_a <- mean(d_all$cnt_sd / d_all$cnt_mean, na.rm=TRUE)
cvc_a <- mean(d_all$cnc_sd / d_all$cnc_mean, na.rm=TRUE)

d_all[is.na(cnt_sd), cnt_sd := cnt_mean * 1.25 * cvt_a]
d_all[is.na(cnc_sd), cnc_sd := cnc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=cnt_mean, sd1i=cnt_sd, n1i=replication,
  m2i=cnc_mean, sd2i=cnc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T), max(plotdat_all$replacement, na.rm=T), length.out = 200)
fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group, levels = c("Maize", "Rice", "Wheat", "Overall"))

line_colors <- c(
  "Maize" = "#b9a6b2",
  "Rice" = "#6d455f",
  "Wheat" = "#6497B7",
  "Overall" = "#D4DFB2"
)

line_types <- c(
  "Maize" = "dashed",
  "Rice" = "73",
  "Wheat" = "dotdash",
  "Overall" = "solid"
)

p_combined <- ggplot(final_df, aes(x = replacement, y = pred, color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("C/N", x = unit(0.5, "npc"), y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white", fontfamily = font_cfg$global_family,
                         fontface = "bold", fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

g <- ggplotGrob(p_combined)

target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w <- 4.0
fixed_panel_h <- 3.2

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx] <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/cn.png"

png(save_path,
    width = target_total_w,
    height = target_total_h,
    units = "in",
    res = 300)

grid.newpage()
grid.draw(g)
dev.off()

message("done")

export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"
fwrite(final_df, export_path)
message("export done")





library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

size_cfg <- list(
  x_panel_width = unit(4, "in"),
  y_panel_height = unit(3.5, "in"),
  dpi = 300
)

path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8){
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  }
  
  r2_values <- sapply(models, function(m){
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  list(
    pred = pred_obj[,1],
    lwr = pred_obj[,2],
    upr = pred_obj[,3]
  )
}

all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(bdt_mean) & !is.na(bdc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$bdt_sd / d_sub$bdt_mean, na.rm=TRUE)
  d_sub[is.na(bdt_sd), bdt_sd := bdt_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$bdc_sd / d_sub$bdc_mean, na.rm=TRUE)
  d_sub[is.na(bdc_sd), bdc_sd := bdc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=bdt_mean, sd1i=bdt_sd, n1i=replication,
    m2i=bdc_mean, sd2i=bdc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T), max(plotdat$replacement, na.rm=T), length.out = 200)
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

d_all <- d1[!is.na(bdt_mean) & !is.na(bdc_mean)]

cvt_a <- mean(d_all$bdt_sd / d_all$bdt_mean, na.rm=TRUE)
cvc_a <- mean(d_all$bdc_sd / d_all$bdc_mean, na.rm=TRUE)

d_all[is.na(bdt_sd), bdt_sd := bdt_mean * 1.25 * cvt_a]
d_all[is.na(bdc_sd), bdc_sd := bdc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=bdt_mean, sd1i=bdt_sd, n1i=replication,
  m2i=bdc_mean, sd2i=bdc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T), max(plotdat_all$replacement, na.rm=T), length.out = 200)
fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group, levels = c("Maize", "Rice", "Wheat", "Overall"))

line_colors <- c(
  "Maize" = "#b9a6b2",
  "Rice" = "#6d455f",
  "Wheat" = "#6497B7",
  "Overall" = "#D4DFB2"
)

line_types <- c(
  "Maize" = "dashed",
  "Rice" = "73",
  "Wheat" = "dotdash",
  "Overall" = "solid"
)

p_combined <- ggplot(final_df, aes(x = replacement, y = pred, color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("BD", x = unit(0.5, "npc"), y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white", fontfamily = font_cfg$global_family,
                         fontface = "bold", fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

g <- ggplotGrob(p_combined)

target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w <- 4.0
fixed_panel_h <- 3.2

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx] <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/bd.png"

png(save_path,
    width = target_total_w,
    height = target_total_h,
    units = "in",
    res = 300)

grid.newpage()
grid.draw(g)
dev.off()

message("done")

export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"
fwrite(final_df, export_path)

message("export done")




# ----------------------------------------------------------
# ph - 三作物 + 总趋势拟合对比图 (固定物理结构对齐版)
# ----------------------------------------------------------
library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8){
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  }
  
  r2_values <- sapply(models, function(m){
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  list(
    pred = pred_obj[,1],
    lwr  = pred_obj[,2],
    upr  = pred_obj[,3]
  )
}

all_preds_list <- list()

for(crop in target_crops){
  
  d_sub <- d1[crop_type == crop & !is.na(pht_mean) & !is.na(phc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$pht_sd / d_sub$pht_mean, na.rm=TRUE)
  d_sub[is.na(pht_sd), pht_sd := pht_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$phc_sd / d_sub$phc_mean, na.rm=TRUE)
  d_sub[is.na(phc_sd), phc_sd := phc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=pht_mean, sd1i=pht_sd, n1i=replication,
    m2i=phc_mean, sd2i=phc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T),
               max(plotdat$replacement, na.rm=T),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

d_all <- d1[!is.na(pht_mean) & !is.na(phc_mean)]

cvt_a <- mean(d_all$pht_sd / d_all$pht_mean, na.rm=TRUE)
cvc_a <- mean(d_all$phc_sd / d_all$phc_mean, na.rm=TRUE)

d_all[is.na(pht_sd), pht_sd := pht_mean * 1.25 * cvt_a]
d_all[is.na(phc_sd), phc_sd := phc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=pht_mean, sd1i=pht_sd, n1i=replication,
  m2i=phc_mean, sd2i=phc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T),
                 max(plotdat_all$replacement, na.rm=T),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group,
                         levels = c("Maize", "Rice", "Wheat", "Overall"))

line_colors <- c(
  "Maize" = "#b9a6b2",
  "Rice" = "#6d455f",
  "Wheat" = "#6497B7",
  "Overall" = "#D4DFB2"
)

line_types <- c(
  "Maize" = "dashed",
  "Rice" = "73",
  "Wheat" = "dotdash",
  "Overall" = "solid"
)

p_combined <- ggplot(final_df, aes(x = replacement, y = pred,
                                   color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1,
               gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("pH",
               x = unit(0.5, "npc"),
               y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white",
                         fontfamily = font_cfg$global_family,
                         fontface = "bold",
                         fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/pH.png"

png(save_path,
    width = target_total_w,
    height = target_total_h,
    units = "in",
    res = 300)

grid.newpage()
grid.draw(g)
dev.off()

fwrite(final_df,
       "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv")









library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8){
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  }
  
  r2_values <- sapply(models, function(m){
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  list(
    pred = pred_obj[,1],
    lwr  = pred_obj[,2],
    upr  = pred_obj[,3]
  )
}

all_preds_list <- list()

for(crop in target_crops){
  
  d_sub <- d1[crop_type == crop & !is.na(nh4t_mean) & !is.na(nh4c_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$nh4t_sd / d_sub$nh4t_mean, na.rm=TRUE)
  d_sub[is.na(nh4t_sd), nh4t_sd := nh4t_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$nh4c_sd / d_sub$nh4c_mean, na.rm=TRUE)
  d_sub[is.na(nh4c_sd), nh4c_sd := nh4c_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=nh4t_mean, sd1i=nh4t_sd, n1i=replication,
    m2i=nh4c_mean, sd2i=nh4c_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T),
               max(plotdat$replacement, na.rm=T),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

d_all <- d1[!is.na(nh4t_mean) & !is.na(nh4c_mean)]

cvt_a <- mean(d_all$nh4t_sd / d_all$nh4t_mean, na.rm=TRUE)
cvc_a <- mean(d_all$nh4c_sd / d_all$nh4c_mean, na.rm=TRUE)

d_all[is.na(nh4t_sd), nh4t_sd := nh4t_mean * 1.25 * cvt_a]
d_all[is.na(nh4c_sd), nh4c_sd := nh4c_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=nh4t_mean, sd1i=nh4t_sd, n1i=replication,
  m2i=nh4c_mean, sd2i=nh4c_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T),
                 max(plotdat_all$replacement, na.rm=T),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)

final_df$group <- factor(final_df$group,
                         levels = c("Maize", "Rice", "Wheat", "Overall"))

line_colors <- c(
  "Maize" = "#b9a6b2",
  "Rice" = "#6d455f",
  "Wheat" = "#6497B7",
  "Overall" = "#D4DFB2"
)

line_types <- c(
  "Maize" = "dashed",
  "Rice" = "73",
  "Wheat" = "dotdash",
  "Overall" = "solid"
)

p_combined <- ggplot(final_df,
                     aes(x = replacement, y = pred,
                         color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1,
               gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("NHN",
               x = unit(0.5, "npc"),
               y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white",
                         fontfamily = font_cfg$global_family,
                         fontface = "bold",
                         fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/NH4.png"

png(save_path,
    width = target_total_w,
    height = target_total_h,
    units = "in",
    res = 300)

grid.newpage()
grid.draw(g)
dev.off()

message("NH4-N ")

fwrite(final_df,
       "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv")



library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,    
  axis_text_size = 24,    
  base_size = 24          
)

target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8)
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  
  r2_values <- sapply(models, function(m){
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  list(pred = pred_obj[,1], lwr = pred_obj[,2], upr = pred_obj[,3])
}

all_preds_list <- list()

for(crop in target_crops){
  
  d_sub <- d1[crop_type == crop & !is.na(mwdt_mean) & !is.na(mwdc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$mwdt_sd / d_sub$mwdt_mean, na.rm=TRUE)
  d_sub[is.na(mwdt_sd), mwdt_sd := mwdt_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$mwdc_sd / d_sub$mwdc_mean, na.rm=TRUE)
  d_sub[is.na(mwdc_sd), mwdc_sd := mwdc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=mwdt_mean, sd1i=mwdt_sd, n1i=replication,
    m2i=mwdc_mean, sd2i=mwdc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T), max(plotdat$replacement, na.rm=T), length.out = 200)
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

d_all <- d1[!is.na(mwdt_mean) & !is.na(mwdc_mean)]

cvt_a <- mean(d_all$mwdt_sd / d_all$mwdt_mean, na.rm=TRUE)
d_all[is.na(mwdt_sd), mwdt_sd := mwdt_mean * 1.25 * cvt_a]

cvc_a <- mean(d_all$mwdc_sd / d_all$mwdc_mean, na.rm=TRUE)
d_all[is.na(mwdc_sd), mwdc_sd := mwdc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=mwdt_mean, sd1i=mwdt_sd, n1i=replication,
  m2i=mwdc_mean, sd2i=mwdc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T), max(plotdat_all$replacement, na.rm=T), length.out = 200)
fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group, levels = c("Maize", "Rice", "Wheat", "Overall"))

line_colors <- c("Maize" = "#b9a6b2", "Rice" = "#6d455f", "Wheat" = "#6497B7", "Overall" = "#D4DFB2")
line_types <- c("Maize" = "dashed", "Rice" = "73", "Wheat" = "dotdash", "Overall" = "solid")

p_combined <- ggplot(final_df, aes(x = replacement, y = pred, color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("MWD", x = unit(0.5, "npc"), y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white", fontfamily = font_cfg$global_family,
                         fontface = "bold", fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/MWD.png"

png(save_path, width = target_total_w, height = target_total_h, units = "in", res = 300)
grid.newpage()
grid.draw(g)
dev.off()

fwrite(final_df, "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv")



library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8)
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  
  r2_values <- sapply(models, function(m){
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  list(pred = pred_obj[,1], lwr = pred_obj[,2], upr = pred_obj[,3])
}

all_preds_list <- list()

for(crop in target_crops){
  
  d_sub <- d1[crop_type == crop & !is.na(soct_mean) & !is.na(socc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$soct_sd / d_sub$soct_mean, na.rm=TRUE)
  d_sub[is.na(soct_sd), soct_sd := soct_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$socc_sd / d_sub$socc_mean, na.rm=TRUE)
  d_sub[is.na(socc_sd), socc_sd := socc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=soct_mean, sd1i=soct_sd, n1i=replication,
    m2i=socc_mean, sd2i=socc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T), max(plotdat$replacement, na.rm=T), length.out = 200)
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

d_all <- d1[!is.na(soct_mean) & !is.na(socc_mean)]

cvt_a <- mean(d_all$soct_sd / d_all$soct_mean, na.rm=TRUE)
d_all[is.na(soct_sd), soct_sd := soct_mean * 1.25 * cvt_a]

cvc_a <- mean(d_all$socc_sd / d_all$socc_mean, na.rm=TRUE)
d_all[is.na(socc_sd), socc_sd := socc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=soct_mean, sd1i=soct_sd, n1i=replication,
  m2i=socc_mean, sd2i=socc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T), max(plotdat_all$replacement, na.rm=T), length.out = 200)
fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group, levels = c("Maize", "Rice", "Wheat", "Overall"))

line_colors <- c("Maize" = "#b9a6b2", "Rice" = "#6d455f", "Wheat" = "#6497B7", "Overall" = "#D4DFB2")
line_types <- c("Maize" = "dashed", "Rice" = "73", "Wheat" = "dotdash", "Overall" = "solid")

p_combined <- ggplot(final_df, aes(x = replacement, y = pred, color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("SOC", x = unit(0.5, "npc"), y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white", fontfamily = font_cfg$global_family,
                         fontface = "bold", fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/SOC.png"

png(save_path, width = target_total_w, height = target_total_h, units = "in", res = 300)
grid.newpage()
grid.draw(g)
dev.off()

message("✅ SOC 。")

export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"
fwrite(final_df, export_path)

message("✅ final_df ：", export_path)


# ----------------------------------------------------------
# tn - multi-crop + overall trend fitting plot (fixed physical alignment)
# ----------------------------------------------------------

library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

# --- global configuration ---
font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

# fixed physical size
target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

# -------------------------------
# 1. data loading
# -------------------------------
path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

# -------------------------------
# 2. model fitting function
# -------------------------------
fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  if(nrow(df) > 8)
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  
  r2_values <- sapply(models, function(m) {
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  return(list(
    pred = pred_obj[,1],
    lwr  = pred_obj[,2],
    upr  = pred_obj[,3]
  ))
}

# -------------------------------
# 3. loop calculation
# -------------------------------
all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(tnt_mean) & !is.na(tnc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$tnt_sd / d_sub$tnt_mean, na.rm=TRUE)
  d_sub[is.na(tnt_sd), tnt_sd := tnt_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$tnc_sd / d_sub$tnc_mean, na.rm=TRUE)
  d_sub[is.na(tnc_sd), tnc_sd := tnc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=tnt_mean, sd1i=tnt_sd, n1i=replication,
    m2i=tnc_mean, sd2i=tnc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T),
               max(plotdat$replacement, na.rm=T),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

# overall
d_all <- d1[!is.na(tnt_mean) & !is.na(tnc_mean)]
cvt_a <- mean(d_all$tnt_sd / d_all$tnt_mean, na.rm=TRUE)
cvc_a <- mean(d_all$tnc_sd / d_all$tnc_mean, na.rm=TRUE)

d_all[is.na(tnt_sd), tnt_sd := tnt_mean * 1.25 * cvt_a]
d_all[is.na(tnc_sd), tnc_sd := tnc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=tnt_mean, sd1i=tnt_sd, n1i=replication,
  m2i=tnc_mean, sd2i=tnc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T),
                 max(plotdat_all$replacement, na.rm=T),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group,
                         levels = c("Maize", "Rice", "Wheat", "Overall"))

# -------------------------------
# 4. plot
# -------------------------------
line_colors <- c(
  "Maize" = "#b9a6b2",
  "Rice" = "#6d455f",
  "Wheat" = "#6497B7",
  "Overall" = "#D4DFB2"
)

line_types <- c(
  "Maize" = "dashed",
  "Rice" = "73",
  "Wheat" = "dotdash",
  "Overall" = "solid"
)

p_combined <- ggplot(final_df,
                     aes(x = replacement, y = pred,
                         color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("TN",
               x = unit(0.5, "npc"),
               y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white",
                         fontfamily = font_cfg$global_family,
                         fontface = "bold",
                         fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

# -------------------------------
# 5. physical alignment
# -------------------------------
g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

# -------------------------------
# 6. save
# -------------------------------
save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/tn.png"

png(save_path,
    width = target_total_w,
    height = target_total_h,
    units = "in",
    res = 300)

grid.newpage()
grid.draw(g)
dev.off()

message("TN plot saved successfully.")

# -------------------------------
# 7. export data
# -------------------------------
export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"

fwrite(final_df, export_path)

message("final_df exported:", export_path)




# ----------------------------------------------------------
# an - multi-crop + overall trend fitting plot (fixed physical alignment)
# ----------------------------------------------------------

library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

# --- global configuration ---
font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

# fixed physical size
target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

# -------------------------------
# 1. data loading
# -------------------------------
path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

# -------------------------------
# 2. model fitting function
# -------------------------------
fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  if(nrow(df) > 8)
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  
  r2_values <- sapply(models, function(m) {
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  return(list(
    pred = pred_obj[,1],
    lwr  = pred_obj[,2],
    upr  = pred_obj[,3]
  ))
}

# -------------------------------
# 3. loop calculation
# -------------------------------
all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(ant_mean) & !is.na(anc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$ant_sd / d_sub$ant_mean, na.rm=TRUE)
  d_sub[is.na(ant_sd), ant_sd := ant_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$anc_sd / d_sub$anc_mean, na.rm=TRUE)
  d_sub[is.na(anc_sd), anc_sd := anc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=ant_mean, sd1i=ant_sd, n1i=replication,
    m2i=anc_mean, sd2i=anc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T),
               max(plotdat$replacement, na.rm=T),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

# -------------------------------
# overall
# -------------------------------
d_all <- d1[!is.na(ant_mean) & !is.na(anc_mean)]

cvt_a <- mean(d_all$ant_sd / d_all$ant_mean, na.rm=TRUE)
cvc_a <- mean(d_all$anc_sd / d_all$anc_mean, na.rm=TRUE)

d_all[is.na(ant_sd), ant_sd := ant_mean * 1.25 * cvt_a]
d_all[is.na(anc_sd), anc_sd := anc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=ant_mean, sd1i=ant_sd, n1i=replication,
  m2i=anc_mean, sd2i=anc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T),
                 max(plotdat_all$replacement, na.rm=T),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group,
                         levels = c("Maize", "Rice", "Wheat", "Overall"))

# -------------------------------
# 4. plot
# -------------------------------
line_colors <- c(
  "Maize" = "#b9a6b2",
  "Rice" = "#6d455f",
  "Wheat" = "#6497B7",
  "Overall" = "#D4DFB2"
)

line_types <- c(
  "Maize" = "dashed",
  "Rice" = "73",
  "Wheat" = "dotdash",
  "Overall" = "solid"
)

p_combined <- ggplot(final_df,
                     aes(x = replacement, y = pred,
                         color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("AN",
               x = unit(0.5, "npc"),
               y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white",
                         fontfamily = font_cfg$global_family,
                         fontface = "bold",
                         fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

# -------------------------------
# 5. physical alignment
# -------------------------------
g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

# -------------------------------
# 6. save
# -------------------------------
save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/AN.png"

png(save_path,
    width = target_total_w,
    height = target_total_h,
    units = "in",
    res = 300)

grid.newpage()
grid.draw(g)
dev.off()

message("AN plot saved successfully.")

# -------------------------------
# 7. export data
# -------------------------------
export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"

fwrite(final_df, export_path)

message("final_df exported:", export_path)




# ----------------------------------------------------------
# ap - multi-crop + overall trend fitting plot (fixed physical alignment)
# ----------------------------------------------------------

library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

# --- global configuration ---
font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

# fixed physical size
target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

# -------------------------------
# 1. data loading
# -------------------------------
path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

# -------------------------------
# 2. model fitting function
# -------------------------------
fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8)
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  
  r2_values <- sapply(models, function(m) {
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  return(list(
    pred = pred_obj[,1],
    lwr  = pred_obj[,2],
    upr  = pred_obj[,3]
  ))
}

# -------------------------------
# 3. loop calculation
# -------------------------------
all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(apt_mean) & !is.na(apc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$apt_sd / d_sub$apt_mean, na.rm=TRUE)
  d_sub[is.na(apt_sd), apt_sd := apt_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$apc_sd / d_sub$apc_mean, na.rm=TRUE)
  d_sub[is.na(apc_sd), apc_sd := apc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=apt_mean, sd1i=apt_sd, n1i=replication,
    m2i=apc_mean, sd2i=apc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T),
               max(plotdat$replacement, na.rm=T),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

# -------------------------------
# overall
# -------------------------------
d_all <- d1[!is.na(apt_mean) & !is.na(apc_mean)]

cvt_a <- mean(d_all$apt_sd / d_all$apt_mean, na.rm=TRUE)
cvc_a <- mean(d_all$apc_sd / d_all$apc_mean, na.rm=TRUE)

d_all[is.na(apt_sd), apt_sd := apt_mean * 1.25 * cvt_a]
d_all[is.na(apc_sd), apc_sd := apc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=apt_mean, sd1i=apt_sd, n1i=replication,
  m2i=apc_mean, sd2i=apc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T),
                 max(plotdat_all$replacement, na.rm=T),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group,
                         levels = c("Maize", "Rice", "Wheat", "Overall"))

# -------------------------------
# 4. plot
# -------------------------------
line_colors <- c(
  "Maize" = "#b9a6b2",
  "Rice" = "#6d455f",
  "Wheat" = "#6497B7",
  "Overall" = "#D4DFB2"
)

line_types <- c(
  "Maize" = "dashed",
  "Rice" = "73",
  "Wheat" = "dotdash",
  "Overall" = "solid"
)

p_combined <- ggplot(final_df,
                     aes(x = replacement, y = pred,
                         color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("AP",
               x = unit(0.5, "npc"),
               y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white",
                         fontfamily = font_cfg$global_family,
                         fontface = "bold",
                         fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

# -------------------------------
# 5. physical alignment
# -------------------------------
g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

# -------------------------------
# 6. save
# -------------------------------
save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/AP.png"

png(save_path,
    width = target_total_w,
    height = target_total_h,
    units = "in",
    res = 300)

grid.newpage()
grid.draw(g)
dev.off()

message("AP plot saved successfully.")

# -------------------------------
# 7. export data
# -------------------------------
export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"

fwrite(final_df, export_path)

message("final_df exported:", export_path)





# ----------------------------------------------------------
# no3 - multi-crop + overall trend fitting plot (fixed physical alignment)
# ----------------------------------------------------------

library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

# --- global configuration ---
font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

# fixed physical size
target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

# -------------------------------
# 1. data loading
# -------------------------------
path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

# -------------------------------
# 2. model fitting function
# -------------------------------
fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8)
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  
  r2_values <- sapply(models, function(m) {
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  return(list(
    pred = pred_obj[,1],
    lwr  = pred_obj[,2],
    upr  = pred_obj[,3]
  ))
}

# -------------------------------
# 3. loop calculation
# -------------------------------
all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(no3t_mean) & !is.na(no3c_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$no3t_sd / d_sub$no3t_mean, na.rm=TRUE)
  d_sub[is.na(no3t_sd), no3t_sd := no3t_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$no3c_sd / d_sub$no3c_mean, na.rm=TRUE)
  d_sub[is.na(no3c_sd), no3c_sd := no3c_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=no3t_mean, sd1i=no3t_sd, n1i=replication,
    m2i=no3c_mean, sd2i=no3c_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T),
               max(plotdat$replacement, na.rm=T),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

# -------------------------------
# overall
# -------------------------------
d_all <- d1[!is.na(no3t_mean) & !is.na(no3c_mean)]

cvt_a <- mean(d_all$no3t_sd / d_all$no3t_mean, na.rm=TRUE)
cvc_a <- mean(d_all$no3c_sd / d_all$no3c_mean, na.rm=TRUE)

d_all[is.na(no3t_sd), no3t_sd := no3t_mean * 1.25 * cvt_a]
d_all[is.na(no3c_sd), no3c_sd := no3c_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=no3t_mean, sd1i=no3t_sd, n1i=replication,
  m2i=no3c_mean, sd2i=no3c_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T),
                 max(plotdat_all$replacement, na.rm=T),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group,
                         levels = c("Maize", "Rice", "Wheat", "Overall"))

# -------------------------------
# 4. plot
# -------------------------------
line_colors <- c(
  "Maize" = "#b9a6b2",
  "Rice" = "#6d455f",
  "Wheat" = "#6497B7",
  "Overall" = "#D4DFB2"
)

line_types <- c(
  "Maize" = "dashed",
  "Rice" = "73",
  "Wheat" = "dotdash",
  "Overall" = "solid"
)

p_combined <- ggplot(final_df,
                     aes(x = replacement, y = pred,
                         color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("NO3",
               x = unit(0.5, "npc"),
               y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white",
                         fontfamily = font_cfg$global_family,
                         fontface = "bold",
                         fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

# -------------------------------
# 5. physical alignment
# -------------------------------
g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

# -------------------------------
# 6. save
# -------------------------------
save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/NO3.png"

png(save_path,
    width = target_total_w,
    height = target_total_h,
    units = "in",
    res = 300)

grid.newpage()
grid.draw(g)
dev.off()

message("NO3 plot saved successfully.")

# -------------------------------
# 7. export data
# -------------------------------
export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"

fwrite(final_df, export_path)

message("final_df exported:", export_path)






# ----------------------------------------------------------
# ak - multi-crop + overall trend fitting plot (fixed physical alignment)
# ----------------------------------------------------------

library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

# --- global configuration ---
font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

# fixed physical size
target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

# -------------------------------
# 1. data loading
# -------------------------------
path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

# -------------------------------
# 2. model fitting function
# -------------------------------
fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8)
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  
  r2_values <- sapply(models, function(m) {
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  return(list(
    pred = pred_obj[,1],
    lwr  = pred_obj[,2],
    upr  = pred_obj[,3]
  ))
}

# -------------------------------
# 3. loop calculation
# -------------------------------
all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(akt_mean) & !is.na(akc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$akt_sd / d_sub$akt_mean, na.rm=TRUE)
  d_sub[is.na(akt_sd), akt_sd := akt_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$akc_sd / d_sub$akc_mean, na.rm=TRUE)
  d_sub[is.na(akc_sd), akc_sd := akc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=akt_mean, sd1i=akt_sd, n1i=replication,
    m2i=akc_mean, sd2i=akc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T),
               max(plotdat$replacement, na.rm=T),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

# -------------------------------
# overall
# -------------------------------
d_all <- d1[!is.na(akt_mean) & !is.na(akc_mean)]

cvt_a <- mean(d_all$akt_sd / d_all$akt_mean, na.rm=TRUE)
cvc_a <- mean(d_all$akc_sd / d_all$akc_mean, na.rm=TRUE)

d_all[is.na(akt_sd), akt_sd := akt_mean * 1.25 * cvt_a]
d_all[is.na(akc_sd), akc_sd := akc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=akt_mean, sd1i=akt_sd, n1i=replication,
  m2i=akc_mean, sd2i=akc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T),
                 max(plotdat_all$replacement, na.rm=T),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group,
                         levels = c("Maize", "Rice", "Wheat", "Overall"))

# -------------------------------
# 4. plot
# -------------------------------
line_colors <- c(
  "Maize" = "#b9a6b2",
  "Rice" = "#6d455f",
  "Wheat" = "#6497B7",
  "Overall" = "#D4DFB2"
)

line_types <- c(
  "Maize" = "dashed",
  "Rice" = "73",
  "Wheat" = "dotdash",
  "Overall" = "solid"
)

p_combined <- ggplot(final_df,
                     aes(x = replacement, y = pred,
                         color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("AK",
               x = unit(0.5, "npc"),
               y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white",
                         fontfamily = font_cfg$global_family,
                         fontface = "bold",
                         fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

# -------------------------------
# 5. physical alignment
# -------------------------------
g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

# -------------------------------
# 6. save
# -------------------------------
save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/AK.png"

png(save_path,
    width = target_total_w,
    height = target_total_h,
    units = "in",
    res = 300)

grid.newpage()
grid.draw(g)
dev.off()

message("AK plot saved successfully.")

# -------------------------------
# 7. export data
# -------------------------------
export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"

fwrite(final_df, export_path)

message("final_df exported:", export_path)








# ----------------------------------------------------------
# dh - multi-crop + overall trend fitting plot (fixed physical alignment)
# ----------------------------------------------------------

library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

# --- global configuration ---
font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

# fixed physical size
target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

# -------------------------------
# 1. data loading
# -------------------------------
path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

# -------------------------------
# 2. model fitting function
# -------------------------------
fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8)
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  
  r2_values <- sapply(models, function(m) {
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  return(list(
    pred = pred_obj[,1],
    lwr  = pred_obj[,2],
    upr  = pred_obj[,3]
  ))
}

# -------------------------------
# 3. loop calculation
# -------------------------------
all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(dht_mean) & !is.na(dhc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$dht_sd / d_sub$dht_mean, na.rm=TRUE)
  d_sub[is.na(dht_sd), dht_sd := dht_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$dhc_sd / d_sub$dhc_mean, na.rm=TRUE)
  d_sub[is.na(dhc_sd), dhc_sd := dhc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=dht_mean, sd1i=dht_sd, n1i=replication,
    m2i=dhc_mean, sd2i=dhc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T),
               max(plotdat$replacement, na.rm=T),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

# -------------------------------
# overall
# -------------------------------
d_all <- d1[!is.na(dht_mean) & !is.na(dhc_mean)]

cvt_a <- mean(d_all$dht_sd / d_all$dht_mean, na.rm=TRUE)
cvc_a <- mean(d_all$dhc_sd / d_all$dhc_mean, na.rm=TRUE)

d_all[is.na(dht_sd), dht_sd := dht_mean * 1.25 * cvt_a]
d_all[is.na(dhc_sd), dhc_sd := dhc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=dht_mean, sd1i=dht_sd, n1i=replication,
  m2i=dhc_mean, sd2i=dhc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T),
                 max(plotdat_all$replacement, na.rm=T),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group,
                         levels = c("Maize", "Rice", "Wheat", "Overall"))

# -------------------------------
# 4. plot
# -------------------------------
line_colors <- c(
  "Maize" = "#b9a6b2",
  "Rice" = "#6d455f",
  "Wheat" = "#6497B7",
  "Overall" = "#D4DFB2"
)

line_types <- c(
  "Maize" = "dashed",
  "Rice" = "73",
  "Wheat" = "dotdash",
  "Overall" = "solid"
)

p_combined <- ggplot(final_df,
                     aes(x = replacement, y = pred,
                         color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("DEH",
               x = unit(0.5, "npc"),
               y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white",
                         fontfamily = font_cfg$global_family,
                         fontface = "bold",
                         fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

# -------------------------------
# 5. physical alignment
# -------------------------------
g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

# -------------------------------
# 6. save
# -------------------------------
save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/DH.png"

png(save_path,
    width = target_total_w,
    height = target_total_h,
    units = "in",
    res = 300)

grid.newpage()
grid.draw(g)
dev.off()

message("DH plot saved successfully.")

# -------------------------------
# 7. export data
# -------------------------------
export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"

fwrite(final_df, export_path)

message("final_df exported:", export_path)






# ----------------------------------------------------------
# bg - multi-crop + overall trend fitting plot (fixed physical alignment)
# ----------------------------------------------------------

library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

# --- global configuration ---
font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

# fixed physical size
target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

# -------------------------------
# 1. data loading
# -------------------------------
path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

# -------------------------------
# 2. model fitting function
# -------------------------------
fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8)
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  
  r2_values <- sapply(models, function(m) {
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  return(list(
    pred = pred_obj[,1],
    lwr  = pred_obj[,2],
    upr  = pred_obj[,3]
  ))
}

# -------------------------------
# 3. loop calculation
# -------------------------------
all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(bgt_mean) & !is.na(bgc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$bgt_sd / d_sub$bgt_mean, na.rm=TRUE)
  d_sub[is.na(bgt_sd), bgt_sd := bgt_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$bgc_sd / d_sub$bgc_mean, na.rm=TRUE)
  d_sub[is.na(bgc_sd), bgc_sd := bgc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=bgt_mean, sd1i=bgt_sd, n1i=replication,
    m2i=bgc_mean, sd2i=bgc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T),
               max(plotdat$replacement, na.rm=T),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

# -------------------------------
# overall
# -------------------------------
d_all <- d1[!is.na(bgt_mean) & !is.na(bgc_mean)]

cvt_a <- mean(d_all$bgt_sd / d_all$bgt_mean, na.rm=TRUE)
cvc_a <- mean(d_all$bgc_sd / d_all$bgc_mean, na.rm=TRUE)

d_all[is.na(bgt_sd), bgt_sd := bgt_mean * 1.25 * cvt_a]
d_all[is.na(bgc_sd), bgc_sd := bgc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=bgt_mean, sd1i=bgt_sd, n1i=replication,
  m2i=bgc_mean, sd2i=bgc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T),
                 max(plotdat_all$replacement, na.rm=T),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group,
                         levels = c("Maize", "Rice", "Wheat", "Overall"))

# -------------------------------
# 4. plot
# -------------------------------
line_colors <- c(
  "Maize" = "#b9a6b2",
  "Rice" = "#6d455f",
  "Wheat" = "#6497B7",
  "Overall" = "#D4DFB2"
)

line_types <- c(
  "Maize" = "dashed",
  "Rice" = "73",
  "Wheat" = "dotdash",
  "Overall" = "solid"
)

p_combined <- ggplot(final_df,
                     aes(x = replacement, y = pred,
                         color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("βG",
               x = unit(0.5, "npc"),
               y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white",
                         fontfamily = font_cfg$global_family,
                         fontface = "bold",
                         fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

# -------------------------------
# 5. physical alignment
# -------------------------------
g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

# -------------------------------
# 6. save
# -------------------------------
save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/BG.png"

png(save_path,
    width = target_total_w,
    height = target_total_h,
    units = "in",
    res = 300)

grid.newpage()
grid.draw(g)
dev.off()

message("BG plot saved successfully.")

# -------------------------------
# 7. export data
# -------------------------------
export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"

fwrite(final_df, export_path)

message("final_df exported:", export_path)







# ----------------------------------------------------------
# mbn - Multi-crop + overall trend fitted comparison plot
# ----------------------------------------------------------

library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

# --- 0. global settings ---
font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,    
  axis_text_size = 24,    
  base_size = 24          
)

target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

# -------------------------------
# 1. data loading
# -------------------------------
path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

# -------------------------------
# 2. model fitting function
# -------------------------------
fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  if(nrow(df) > 8)
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  
  r2_values <- sapply(models, function(m){
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  list(pred = pred_obj[,1], lwr = pred_obj[,2], upr = pred_obj[,3])
}

# -------------------------------
# 3. loop calculation
# -------------------------------
all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(mbnt_mean) & !is.na(mbnc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$mbnt_sd / d_sub$mbnt_mean, na.rm=TRUE)
  d_sub[is.na(mbnt_sd), mbnt_sd := mbnt_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$mbnc_sd / d_sub$mbnc_mean, na.rm=TRUE)
  d_sub[is.na(mbnc_sd), mbnc_sd := mbnc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=mbnt_mean, sd1i=mbnt_sd, n1i=replication,
    m2i=mbnc_mean, sd2i=mbnc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=TRUE),
               max(plotdat$replacement, na.rm=TRUE),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

# -------------------------------
# overall
# -------------------------------
d_all <- d1[!is.na(mbnt_mean) & !is.na(mbnc_mean)]

cvt_a <- mean(d_all$mbnt_sd / d_all$mbnt_mean, na.rm=TRUE)
cvc_a <- mean(d_all$mbnc_sd / d_all$mbnc_mean, na.rm=TRUE)

d_all[is.na(mbnt_sd), mbnt_sd := mbnt_mean * 1.25 * cvt_a]
d_all[is.na(mbnc_sd), mbnc_sd := mbnc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=mbnt_mean, sd1i=mbnt_sd, n1i=replication,
  m2i=mbnc_mean, sd2i=mbnc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=TRUE),
                 max(plotdat_all$replacement, na.rm=TRUE),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group, levels = c("Maize", "Rice", "Wheat", "Overall"))

# -------------------------------
# 4. plotting
# -------------------------------
line_colors <- c("Maize"="#b9a6b2","Rice"="#6d455f","Wheat"="#6497B7","Overall"="#D4DFB2")
line_types  <- c("Maize"="dashed","Rice"="73","Wheat"="dotdash","Overall"="solid")

p_combined <- ggplot(final_df, aes(x=replacement, y=pred, color=group, linetype=group)) +
  geom_line(linewidth=2.3) +
  annotation_custom(
    grob=grobTree(
      rectGrob(y=unit(1,"npc"), height=unit(1/8,"npc"),
               vjust=1, gp=gpar(fill="#677986", col=NA, alpha=0.8)),
      textGrob("MBN",
               x=unit(0.5,"npc"),
               y=unit(1-1/16,"npc"),
               gp=gpar(col="white", fontfamily=font_cfg$global_family,
                       fontface="bold", fontsize=font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values=line_colors) +
  scale_linetype_manual(values=line_types) +
  scale_x_continuous(name=NULL, breaks=seq(0,100,25)) +
  scale_y_continuous(name="", expand=expansion(mult=c(0.05,0.2))) +
  theme_minimal(base_size=font_cfg$base_size) +
  theme(
    text=element_text(family=font_cfg$global_family,color="black"),
    panel.grid=element_blank(),
    panel.border=element_rect(color="#9CC6DF", fill=NA, linewidth=0.8),
    axis.text=element_text(color="black", size=font_cfg$axis_text_size),
    axis.ticks.x=element_line(color="black", linewidth=0.8),
    legend.position="none",
    plot.margin=margin(20,20,10,35,"pt")
  )

# -------------------------------
# 5. grob alignment
# -------------------------------
g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name=="panel"]
panel_idy <- g$layout$t[g$layout$name=="panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w,"in")
g$heights[panel_idy] <- unit(fixed_panel_h,"in")

g$widths[1] <- unit(1,"null")
g$widths[length(g$widths)] <- unit(1,"null")
g$heights[1] <- unit(1,"null")
g$heights[length(g$heights)] <- unit(1,"null")

# -------------------------------
# 6. save
# -------------------------------
save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/mbn.png"

png(save_path, width=target_total_w, height=target_total_h, units="in", res=300)
grid.newpage()
grid.draw(g)
dev.off()

message("MBN plot saved.")

# -------------------------------
# 7. export data
# -------------------------------
export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"
fwrite(final_df, export_path)

message("final_df exported.")







library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

# --- 0. global settings ---
font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,    
  axis_text_size = 24,    
  base_size = 24          
)

target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

# -------------------------------
# 1. data loading
# -------------------------------
path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

# -------------------------------
# 2. model function
# -------------------------------
fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8)
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  
  r2_values <- sapply(models, function(m){
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  list(pred = pred_obj[,1], lwr = pred_obj[,2], upr = pred_obj[,3])
}

# -------------------------------
# 3. loop calculation
# -------------------------------
all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(mbct_mean) & !is.na(mbcc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$mbct_sd / d_sub$mbct_mean, na.rm=TRUE)
  d_sub[is.na(mbct_sd), mbct_sd := mbct_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$mbcc_sd / d_sub$mbcc_mean, na.rm=TRUE)
  d_sub[is.na(mbcc_sd), mbcc_sd := mbcc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=mbct_mean, sd1i=mbct_sd, n1i=replication,
    m2i=mbcc_mean, sd2i=mbcc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=TRUE),
               max(plotdat$replacement, na.rm=TRUE),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

# -------------------------------
# overall
# -------------------------------
d_all <- d1[!is.na(mbct_mean) & !is.na(mbcc_mean)]

cvt_a <- mean(d_all$mbct_sd / d_all$mbct_mean, na.rm=TRUE)
cvc_a <- mean(d_all$mbcc_sd / d_all$mbcc_mean, na.rm=TRUE)

d_all[is.na(mbct_sd), mbct_sd := mbct_mean * 1.25 * cvt_a]
d_all[is.na(mbcc_sd), mbcc_sd := mbcc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=mbct_mean, sd1i=mbct_sd, n1i=replication,
  m2i=mbcc_mean, sd2i=mbcc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=TRUE),
                 max(plotdat_all$replacement, na.rm=TRUE),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group, levels = c("Maize", "Rice", "Wheat", "Overall"))

# -------------------------------
# 4. plotting
# -------------------------------
line_colors <- c("Maize"="#b9a6b2","Rice"="#6d455f","Wheat"="#6497B7","Overall"="#D4DFB2")
line_types  <- c("Maize"="dashed","Rice"="73","Wheat"="dotdash","Overall"="solid")

p_combined <- ggplot(final_df, aes(x=replacement, y=pred, color=group, linetype=group)) +
  geom_line(linewidth=2.3) +
  annotation_custom(
    grob=grobTree(
      rectGrob(y=unit(1,"npc"), height=unit(1/8,"npc"),
               vjust=1, gp=gpar(fill="#677986", col=NA, alpha=0.8)),
      textGrob("MBC",
               x=unit(0.5,"npc"),
               y=unit(1-1/16,"npc"),
               gp=gpar(col="white", fontfamily=font_cfg$global_family,
                       fontface="bold", fontsize=font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values=line_colors) +
  scale_linetype_manual(values=line_types) +
  scale_x_continuous(name=NULL, breaks=seq(0,100,25)) +
  scale_y_continuous(name="", expand=expansion(mult=c(0.05,0.2))) +
  theme_minimal(base_size=font_cfg$base_size) +
  theme(
    text=element_text(family=font_cfg$global_family,color="black"),
    panel.grid=element_blank(),
    panel.border=element_rect(color="#9CC6DF", fill=NA, linewidth=0.8),
    axis.text=element_text(color="black", size=font_cfg$axis_text_size),
    axis.ticks.x=element_line(linewidth=0.8),
    legend.position="none",
    plot.margin=margin(20,20,10,35,"pt")
  )

# -------------------------------
# 5. grob alignment
# -------------------------------
g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name=="panel"]
panel_idy <- g$layout$t[g$layout$name=="panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w,"in")
g$heights[panel_idy] <- unit(fixed_panel_h,"in")

g$widths[1] <- unit(1,"null")
g$widths[length(g$widths)] <- unit(1,"null")
g$heights[1] <- unit(1,"null")
g$heights[length(g$heights)] <- unit(1,"null")

# -------------------------------
# 6. save
# -------------------------------
save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/mbc.png"

png(save_path, width=target_total_w, height=target_total_h, units="in", res=300)
grid.newpage()
grid.draw(g)
dev.off()

message("MBC plot saved.")

# -------------------------------
# 7. export data
# -------------------------------
export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"
fwrite(final_df, export_path)

message("final_df exported.")







library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

# --- 0. global configuration ---
font_cfg <- list(
  global_family = "Arial",
  box_title_size = 22,
  axis_text_size = 24,
  base_size = 24
)

# core figure size settings
target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

# -------------------------------
# 1. data loading & preprocessing
# -------------------------------
path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

# -------------------------------
# 2. model fitting function
# -------------------------------
fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8){
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  }
  
  r2_values <- sapply(models, function(m){
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  return(list(pred = pred_obj[,1], lwr = pred_obj[,2], upr = pred_obj[,3]))
}

# -------------------------------
# 3. loop calculation
# -------------------------------
all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(shannonbt_mean) & !is.na(shannonbc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$shannonbt_sd / d_sub$shannonbt_mean, na.rm=TRUE)
  d_sub[is.na(shannonbt_sd), shannonbt_sd := shannonbt_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$shannonbc_sd / d_sub$shannonbc_mean, na.rm=TRUE)
  d_sub[is.na(shannonbc_sd), shannonbc_sd := shannonbc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=shannonbt_mean, sd1i=shannonbt_sd, n1i=replication,
    m2i=shannonbc_mean, sd2i=shannonbc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T), max(plotdat$replacement, na.rm=T), length.out = 200)
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

# overall curve
d_all <- d1[!is.na(shannonbt_mean) & !is.na(shannonbc_mean)]

cvt_a <- mean(d_all$shannonbt_sd / d_all$shannonbt_mean, na.rm=TRUE)
cvc_a <- mean(d_all$shannonbc_sd / d_all$shannonbc_mean, na.rm=TRUE)

d_all[is.na(shannonbt_sd), shannonbt_sd := shannonbt_mean * 1.25 * cvt_a]
d_all[is.na(shannonbc_sd), shannonbc_sd := shannonbc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=shannonbt_mean, sd1i=shannonbt_sd, n1i=replication,
  m2i=shannonbc_mean, sd2i=shannonbc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T), max(plotdat_all$replacement, na.rm=T), length.out = 200)
fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group, levels = c("Maize", "Rice", "Wheat", "Overall"))

# -------------------------------
# 4. plotting
# -------------------------------
line_colors <- c("Maize" = "#b9a6b2", "Rice" = "#6d455f", "Wheat" = "#6497B7", "Overall" = "#D4DFB2")
line_types <- c("Maize" = "dashed", "Rice" = "73", "Wheat" = "dotdash", "Overall" = "solid")

p_combined <- ggplot(final_df, aes(x = replacement, y = pred, color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("S-B", x = unit(0.5, "npc"), y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white", fontfamily = font_cfg$global_family,
                         fontface = "bold", fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

# -------------------------------
# 5. grob alignment
# -------------------------------
g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

# -------------------------------
# 6. save
# -------------------------------
save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/Bacterial_shannon.png"

png(save_path, width = target_total_w, height = target_total_h, units = "in", res = 300)
grid.newpage()
grid.draw(g)
dev.off()

message("Bacterial Shannon saved.")

# -------------------------------
# 7. export data
# -------------------------------
export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"

fwrite(final_df, export_path)

message("final_df exported.")








library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

# --- 0. global configuration ---
font_cfg <- list(
  global_family = "Arial",
  box_title_size = 22,
  axis_text_size = 24,
  base_size = 24
)

# fixed figure dimensions
target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

# -------------------------------
# 1. data loading
# -------------------------------
path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

# -------------------------------
# 2. model fitting function
# -------------------------------
fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8){
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  }
  
  r2_values <- sapply(models, function(m){
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  return(list(pred = pred_obj[,1], lwr = pred_obj[,2], upr = pred_obj[,3]))
}

# -------------------------------
# 3. loop calculation
# -------------------------------
all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(shannonft_mean) & !is.na(shannonfc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$shannonft_sd / d_sub$shannonft_mean, na.rm=TRUE)
  d_sub[is.na(shannonft_sd), shannonft_sd := shannonft_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$shannonfc_sd / d_sub$shannonfc_mean, na.rm=TRUE)
  d_sub[is.na(shannonfc_sd), shannonfc_sd := shannonfc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=shannonft_mean, sd1i=shannonft_sd, n1i=replication,
    m2i=shannonfc_mean, sd2i=shannonfc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T), max(plotdat$replacement, na.rm=T), length.out = 200)
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

# overall curve
d_all <- d1[!is.na(shannonft_mean) & !is.na(shannonfc_mean)]

cvt_a <- mean(d_all$shannonft_sd / d_all$shannonft_mean, na.rm=TRUE)
cvc_a <- mean(d_all$shannonfc_sd / d_all$shannonfc_mean, na.rm=TRUE)

d_all[is.na(shannonft_sd), shannonft_sd := shannonft_mean * 1.25 * cvt_a]
d_all[is.na(shannonfc_sd), shannonfc_sd := shannonfc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=shannonft_mean, sd1i=shannonft_sd, n1i=replication,
  m2i=shannonfc_mean, sd2i=shannonfc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T), max(plotdat_all$replacement, na.rm=T), length.out = 200)
fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group, levels = c("Maize", "Rice", "Wheat", "Overall"))

# -------------------------------
# 4. plotting
# -------------------------------
line_colors <- c("Maize" = "#b9a6b2", "Rice" = "#6d455f", "Wheat" = "#6497B7", "Overall" = "#D4DFB2")
line_types <- c("Maize" = "dashed", "Rice" = "73", "Wheat" = "dotdash", "Overall" = "solid")

p_combined <- ggplot(final_df, aes(x = replacement, y = pred, color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("S-F", x = unit(0.5, "npc"), y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white", fontfamily = font_cfg$global_family,
                         fontface = "bold", fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

# -------------------------------
# 5. grob alignment
# -------------------------------
g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

# -------------------------------
# 6. save
# -------------------------------
save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/Fungal_shannon.png"

png(save_path, width = target_total_w, height = target_total_h, units = "in", res = 300)
grid.newpage()
grid.draw(g)
dev.off()

message("Fungal Shannon saved.")

# -------------------------------
# 7. export data
# -------------------------------
export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"

fwrite(final_df, export_path)

message("final_df exported.")








# ----------------------------------------------------------
# urea - 3 crops + overall trend fitting (standardized layout)
# ----------------------------------------------------------

library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

# --- 0. Global configuration ---
font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

# Fixed physical dimensions
target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

# -------------------------------
# 1. Data loading
# -------------------------------
path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

# -------------------------------
# 2. Model fitting function
# -------------------------------
fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  if(nrow(df) > 8)
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  
  r2_values <- sapply(models, function(m){
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  list(
    pred = pred_obj[,1],
    lwr  = pred_obj[,2],
    upr  = pred_obj[,3]
  )
}

# -------------------------------
# 3. Computation
# -------------------------------
all_preds_list <- list()

for(crop in target_crops){
  
  d_sub <- d1[crop_type == crop & !is.na(ureat_mean) & !is.na(ureac_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$ureat_sd / d_sub$ureat_mean, na.rm=TRUE)
  d_sub[is.na(ureat_sd), ureat_sd := ureat_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$ureac_sd / d_sub$ureac_mean, na.rm=TRUE)
  d_sub[is.na(ureac_sd), ureac_sd := ureac_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=ureat_mean, sd1i=ureat_sd, n1i=replication,
    m2i=ureac_mean, sd2i=ureac_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T),
               max(plotdat$replacement, na.rm=T),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

# Overall trend
d_all <- d1[!is.na(ureat_mean) & !is.na(ureac_mean)]

cvt_a <- mean(d_all$ureat_sd / d_all$ureat_mean, na.rm=TRUE)
cvc_a <- mean(d_all$ureac_sd / d_all$ureac_mean, na.rm=TRUE)

d_all[is.na(ureat_sd), ureat_sd := ureat_mean * 1.25 * cvt_a]
d_all[is.na(ureac_sd), ureac_sd := ureac_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=ureat_mean, sd1i=ureat_sd, n1i=replication,
  m2i=ureac_mean, sd2i=ureac_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T),
                 max(plotdat_all$replacement, na.rm=T),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group,
                         levels = c("Maize","Rice","Wheat","Overall"))

# -------------------------------
# 4. Plot
# -------------------------------
line_colors <- c(
  "Maize" = "#b9a6b2",
  "Rice" = "#6d455f",
  "Wheat" = "#6497B7",
  "Overall" = "#D4DFB2"
)

line_types <- c(
  "Maize" = "dashed",
  "Rice" = "73",
  "Wheat" = "dotdash",
  "Overall" = "solid"
)

p_combined <- ggplot(final_df, aes(x = replacement, y = pred,
                                   color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("UREA", x = unit(0.5, "npc"), y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white",
                         fontfamily = font_cfg$global_family,
                         fontface = "bold",
                         fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

# -------------------------------
# 5. Layout fix
# -------------------------------
g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

# -------------------------------
# 6. Save
# -------------------------------
save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/urea.png"

png(save_path, width = target_total_w, height = target_total_h, units = "in", res = 300)
grid.newpage()
grid.draw(g)
dev.off()

message("Urea plot saved successfully.")

# -------------------------------
# 7. Export data
# -------------------------------
export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"
fwrite(final_df, export_path)

message("Final data exported successfully.")












# ----------------------------------------------------------
# cat - 3 crops + overall trend fitting (standardized layout)
# ----------------------------------------------------------

library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

# --- 0. Global configuration ---
font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

# Fixed physical dimensions
target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

# -------------------------------
# 1. Data loading
# -------------------------------
path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

# -------------------------------
# 2. Model fitting function
# -------------------------------
fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear    = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8)
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  
  r2_values <- sapply(models, function(m){
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  list(
    pred = pred_obj[,1],
    lwr  = pred_obj[,2],
    upr  = pred_obj[,3]
  )
}

# -------------------------------
# 3. Computation
# -------------------------------
all_preds_list <- list()

for(crop in target_crops){
  
  d_sub <- d1[crop_type == crop & !is.na(catt_mean) & !is.na(catc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$catt_sd / d_sub$catt_mean, na.rm=TRUE)
  d_sub[is.na(catt_sd), catt_sd := catt_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$catc_sd / d_sub$catc_mean, na.rm=TRUE)
  d_sub[is.na(catc_sd), catc_sd := catc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=catt_mean, sd1i=catt_sd, n1i=replication,
    m2i=catc_mean, sd2i=catc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=T),
               max(plotdat$replacement, na.rm=T),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

# Overall
d_all <- d1[!is.na(catt_mean) & !is.na(catc_mean)]

cvt_a <- mean(d_all$catt_sd / d_all$catt_mean, na.rm=TRUE)
cvc_a <- mean(d_all$catc_sd / d_all$catc_mean, na.rm=TRUE)

d_all[is.na(catt_sd), catt_sd := catt_mean * 1.25 * cvt_a]
d_all[is.na(catc_sd), catc_sd := catc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=catt_mean, sd1i=catt_sd, n1i=replication,
  m2i=catc_mean, sd2i=catc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=T),
                 max(plotdat_all$replacement, na.rm=T),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group, levels = c("Maize","Rice","Wheat","Overall"))

# -------------------------------
# 4. Plot
# -------------------------------
line_colors <- c(
  "Maize" = "#b9a6b2",
  "Rice" = "#6d455f",
  "Wheat" = "#6497B7",
  "Overall" = "#D4DFB2"
)

line_types <- c(
  "Maize" = "dashed",
  "Rice" = "73",
  "Wheat" = "dotdash",
  "Overall" = "solid"
)

p_combined <- ggplot(final_df, aes(x = replacement, y = pred,
                                   color = group, linetype = group)) +
  geom_line(linewidth = 2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y = unit(1, "npc"), height = unit(1/8, "npc"),
               vjust = 1, gp = gpar(fill = "#677986", col = NA, alpha = 0.8)),
      textGrob("CAT", x = unit(0.5, "npc"), y = unit(1 - 1/16, "npc"),
               gp = gpar(col = "white",
                         fontfamily = font_cfg$global_family,
                         fontface = "bold",
                         fontsize = font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = NULL, breaks = seq(0, 100, 25)) +
  scale_y_continuous(name = "", expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal(base_size = font_cfg$base_size) +
  theme(
    text = element_text(family = font_cfg$global_family, color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "#9CC6DF", fill = NA, linewidth = 0.8),
    axis.text = element_text(color = "black", size = font_cfg$axis_text_size),
    axis.ticks.x = element_line(color = "black", linewidth = 0.8),
    legend.position = "none",
    plot.margin = margin(20, 20, 10, 35, "pt")
  )

# -------------------------------
# 5. Layout fix
# -------------------------------
g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name == "panel"]
panel_idy <- g$layout$t[g$layout$name == "panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w, "in")
g$heights[panel_idy] <- unit(fixed_panel_h, "in")

g$widths[1] <- unit(1, "null")
g$widths[length(g$widths)] <- unit(1, "null")
g$heights[1] <- unit(1, "null")
g$heights[length(g$heights)] <- unit(1, "null")

# -------------------------------
# 6. Save
# -------------------------------
save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/Catalase.png"

png(save_path, width = target_total_w, height = target_total_h, units = "in", res = 300)
grid.newpage()
grid.draw(g)
dev.off()

message("Plot saved.")

# -------------------------------
# 7. Export data
# -------------------------------
export_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv"
fwrite(final_df, export_path)

message("Data exported.")







library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

font_cfg <- list(
  global_family = "Arial",
  box_title_size = 26,
  axis_text_size = 24,
  base_size = 24
)

target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8){
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  }
  
  r2_values <- sapply(models, function(m){
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  list(
    pred = pred_obj[,1],
    lwr  = pred_obj[,2],
    upr  = pred_obj[,3]
  )
}

all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(catt_mean) & !is.na(catc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$catt_sd / d_sub$catt_mean, na.rm=TRUE)
  d_sub[is.na(catt_sd), catt_sd := catt_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$catc_sd / d_sub$catc_mean, na.rm=TRUE)
  d_sub[is.na(catc_sd), catc_sd := catc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=catt_mean, sd1i=catt_sd, n1i=replication,
    m2i=catc_mean, sd2i=catc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=TRUE),
               max(plotdat$replacement, na.rm=TRUE),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

d_all <- d1[!is.na(catt_mean) & !is.na(catc_mean)]

cvt_a <- mean(d_all$catt_sd / d_all$catt_mean, na.rm=TRUE)
cvc_a <- mean(d_all$catc_sd / d_all$catc_mean, na.rm=TRUE)

d_all[is.na(catt_sd), catt_sd := catt_mean * 1.25 * cvt_a]
d_all[is.na(catc_sd), catc_sd := catc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=catt_mean, sd1i=catt_sd, n1i=replication,
  m2i=catc_mean, sd2i=catc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=TRUE),
                 max(plotdat_all$replacement, na.rm=TRUE),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group, levels = c("Maize","Rice","Wheat","Overall"))

line_colors <- c("Maize"="#b9a6b2","Rice"="#6d455f","Wheat"="#6497B7","Overall"="#D4DFB2")
line_types  <- c("Maize"="dashed","Rice"="73","Wheat"="dotdash","Overall"="solid")

p_combined <- ggplot(final_df, aes(x=replacement,y=pred,color=group,linetype=group)) +
  geom_line(linewidth=2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y=unit(1,"npc"), height=unit(1/8,"npc"),
               vjust=1, gp=gpar(fill="#677986", col=NA, alpha=0.8)),
      textGrob("CAT",
               x=unit(0.5,"npc"),
               y=unit(1-1/16,"npc"),
               gp=gpar(col="white",
                       fontfamily=font_cfg$global_family,
                       fontface="bold",
                       fontsize=font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values=line_colors) +
  scale_linetype_manual(values=line_types) +
  scale_x_continuous(breaks=seq(0,100,25)) +
  scale_y_continuous(expand=expansion(mult=c(0.05,0.2))) +
  theme_minimal(base_size=font_cfg$base_size) +
  theme(
    text = element_text(family=font_cfg$global_family, color="black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color="#9CC6DF", fill=NA, linewidth=0.8),
    axis.text = element_text(size=font_cfg$axis_text_size),
    axis.ticks.x = element_line(linewidth=0.8),
    legend.position="none",
    plot.margin = margin(20,20,10,35,"pt")
  )

g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name=="panel"]
panel_idy <- g$layout$t[g$layout$name=="panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w,"in")
g$heights[panel_idy] <- unit(fixed_panel_h,"in")

g$widths[1] <- unit(1,"null")
g$widths[length(g$widths)] <- unit(1,"null")
g$heights[1] <- unit(1,"null")
g$heights[length(g$heights)] <- unit(1,"null")

save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/Catalase.png"

png(save_path, width=target_total_w, height=target_total_h, units="in", res=300)
grid.newpage()
grid.draw(g)
dev.off()

fwrite(final_df,
       "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv")
















# ----------------------------------------------------------
# phooh - 三作物 + 总趋势拟合对比图 (标准化物理对齐版)
# ----------------------------------------------------------
library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(stringr)
library(grid)

font_cfg <- list(
  global_family = "Arial",
  box_title_size = 22,
  axis_text_size = 24,
  base_size = 24
)

target_total_w <- 5.5
target_total_h <- 5.0
fixed_panel_w  <- 4.0
fixed_panel_h  <- 3.2

path_xlsx <- 'D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx'
d1 <- read_xlsx(path_xlsx, sheet = 3)
d1 <- as.data.table(d1)

setnames(d1, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d1))))
setnames(d1, tolower(names(d1)))

d1[, crop_type := tolower(str_trim(crop_type))]
target_crops <- c("maize", "rice", "wheat")

fit_best_model_extended <- function(y, x, x_new){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 6) return(NULL)
  
  models <- list(
    linear = tryCatch(lm(y ~ x, data = df), error=function(e) NULL),
    quadratic = tryCatch(lm(y ~ x + I(x^2), data = df), error=function(e) NULL)
  )
  
  if(nrow(df) > 8){
    models$cubic <- tryCatch(lm(y ~ x + I(x^2) + I(x^3), data = df), error=function(e) NULL)
  }
  
  r2_values <- sapply(models, function(m){
    if(is.null(m)) return(-Inf)
    summary(m)$adj.r.squared
  })
  
  best_mod <- models[[names(which.max(r2_values))]]
  pred_obj <- predict(best_mod, newdata = data.frame(x = x_new), interval = "confidence")
  
  list(
    pred = pred_obj[,1],
    lwr  = pred_obj[,2],
    upr  = pred_obj[,3]
  )
}

all_preds_list <- list()

for(crop in target_crops){
  d_sub <- d1[crop_type == crop & !is.na(phooht_mean) & !is.na(phoohc_mean)]
  if(nrow(d_sub) < 6) next
  
  cvt <- mean(d_sub$phooht_sd / d_sub$phooht_mean, na.rm=TRUE)
  d_sub[is.na(phooht_sd), phooht_sd := phooht_mean * 1.25 * cvt]
  
  cvc <- mean(d_sub$phoohc_sd / d_sub$phoohc_mean, na.rm=TRUE)
  d_sub[is.na(phoohc_sd), phoohc_sd := phoohc_mean * 1.25 * cvc]
  
  es <- escalc(
    measure="ROM",
    m1i=phooht_mean, sd1i=phooht_sd, n1i=replication,
    m2i=phoohc_mean, sd2i=phoohc_sd, n2i=replication,
    data=d_sub
  )
  
  plotdat <- as.data.table(es)
  plotdat[, pct := (exp(yi) - 1) * 100]
  plotdat[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]
  
  new_x <- seq(min(plotdat$replacement, na.rm=TRUE),
               max(plotdat$replacement, na.rm=TRUE),
               length.out = 200)
  
  fit_res <- fit_best_model_extended(plotdat$pct, plotdat$replacement, new_x)
  
  if(!is.null(fit_res)){
    all_preds_list[[crop]] <- data.frame(
      replacement = new_x,
      pred = fit_res$pred,
      group = str_to_title(crop)
    )
  }
}

d_all <- d1[!is.na(phooht_mean) & !is.na(phoohc_mean)]

cvt_a <- mean(d_all$phooht_sd / d_all$phooht_mean, na.rm=TRUE)
cvc_a <- mean(d_all$phoohc_sd / d_all$phoohc_mean, na.rm=TRUE)

d_all[is.na(phooht_sd), phooht_sd := phooht_mean * 1.25 * cvt_a]
d_all[is.na(phoohc_sd), phoohc_sd := phoohc_mean * 1.25 * cvc_a]

es_all <- escalc(
  measure="ROM",
  m1i=phooht_mean, sd1i=phooht_sd, n1i=replication,
  m2i=phoohc_mean, sd2i=phoohc_sd, n2i=replication,
  data=d_all
)

plotdat_all <- as.data.table(es_all)
plotdat_all[, pct := (exp(yi) - 1) * 100]
plotdat_all[, replacement := as.numeric(str_extract(as.character(replacement), "\\d+\\.?\\d*"))]

new_x_all <- seq(min(plotdat_all$replacement, na.rm=TRUE),
                 max(plotdat_all$replacement, na.rm=TRUE),
                 length.out = 200)

fit_all <- fit_best_model_extended(plotdat_all$pct, plotdat_all$replacement, new_x_all)

if(!is.null(fit_all)){
  all_preds_list[["overall"]] <- data.frame(
    replacement = new_x_all,
    pred = fit_all$pred,
    group = "Overall"
  )
}

final_df <- bind_rows(all_preds_list)
final_df$group <- factor(final_df$group, levels = c("Maize","Rice","Wheat","Overall"))

line_colors <- c("Maize"="#b9a6b2","Rice"="#6d455f","Wheat"="#6497B7","Overall"="#D4DFB2")
line_types  <- c("Maize"="dashed","Rice"="73","Wheat"="dotdash","Overall"="solid")

p_combined <- ggplot(final_df, aes(x=replacement,y=pred,color=group,linetype=group)) +
  geom_line(linewidth=2.3) +
  annotation_custom(
    grob = grobTree(
      rectGrob(y=unit(1,"npc"), height=unit(1/8,"npc"),
               vjust=1, gp=gpar(fill="#677986", col=NA, alpha=0.8)),
      textGrob("ALP",
               x=unit(0.5,"npc"),
               y=unit(1-1/16,"npc"),
               gp=gpar(col="white",
                       fontfamily=font_cfg$global_family,
                       fontface="bold",
                       fontsize=font_cfg$box_title_size))
    )
  ) +
  scale_color_manual(values=line_colors) +
  scale_linetype_manual(values=line_types) +
  scale_x_continuous(breaks=seq(0,100,25)) +
  scale_y_continuous(expand=expansion(mult=c(0.05,0.2))) +
  theme_minimal(base_size=font_cfg$base_size) +
  theme(
    text = element_text(family=font_cfg$global_family, color="black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color="#9CC6DF", fill=NA, linewidth=0.8),
    axis.text = element_text(size=font_cfg$axis_text_size),
    axis.ticks.x = element_line(linewidth=0.8),
    legend.position="none",
    plot.margin = margin(20,20,10,35,"pt")
  )

g <- ggplotGrob(p_combined)

panel_idx <- g$layout$l[g$layout$name=="panel"]
panel_idy <- g$layout$t[g$layout$name=="panel"]

g$widths[panel_idx]  <- unit(fixed_panel_w,"in")
g$heights[panel_idy] <- unit(fixed_panel_h,"in")

g$widths[1] <- unit(1,"null")
g$widths[length(g$widths)] <- unit(1,"null")
g$heights[1] <- unit(1,"null")
g$heights[length(g$heights)] <- unit(1,"null")

save_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/phooh.png"

png(save_path, width=target_total_w, height=target_total_h, units="in", res=300)
grid.newpage()
grid.draw(g)
dev.off()

fwrite(final_df,
       "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/1.csv")








# ============================================================
# 20 PNG panel: 4 × 5
# + a–t tags (12 pt, bold)
# + global axis labels
# ============================================================

library(ggplot2)
library(patchwork)
library(png)
library(grid)
library(cowplot)

png_to_ggplot <- function(path) {
  img <- png::readPNG(path)
  ggplot() +
    annotation_custom(
      rasterGrob(
        img,
        width  = unit(1, "npc"),
        height = unit(1, "npc")
      )
    ) +
    theme_void()
}

img_paths <- c(
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/MWD.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/BD.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/pH.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/SOC.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/cn.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/tn.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/NH4.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/NO3.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/AP.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/ak.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/mbn.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/mbc.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/urea.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/Dehydrogenase.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/Catalase.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/bg.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/phoh.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/phooh.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/Bacterial shannon.png",
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/Fungal shannon.png"
)

plots <- lapply(img_paths, png_to_ggplot)

panel_plot <- wrap_plots(
  plots,
  ncol = 4,
  nrow = 5
) +
  plot_annotation(
    tag_levels = "a",
    tag_suffix = ""
  ) &
  theme(
    plot.tag = element_text(
      size = 12,
      family = "Arial",
      face = "bold"
    ),
    plot.tag.position = c(0.02, 0.98)
  )

final_plot <- ggdraw(panel_plot) +
  theme(
    plot.margin = margin(
      t = 10,
      r = 10,
      b = 20,
      l = 20
    )
  ) +
  draw_label(
    "Effect size (%)",
    x = -0.01,
    y = 0.5,
    angle = 90,
    size = 12,
    fontfamily = "Arial",
    fontface = "plain"
  ) +
  draw_label(
    "Substitution ratio (%)",
    x = 0.5,
    y = -0.01,
    size = 12,
    fontfamily = "Arial",
    fontface = "plain"
  )

ggsave(
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/土壤指标/zong.png",
  plot = final_plot,
  width = 18,
  height = 18 * 35 / 32,
  units = "cm",
  dpi = 300,
  bg = "white"
)