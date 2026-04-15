# ============================================================
# CV of final effect size (ROM) – Full script
# ============================================================

library(data.table)
library(readxl)
library(metafor)
library(openxlsx)

# ============================================================
# 1) Read data
# ============================================================

d1 <- read_xlsx(
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx",
  sheet = 3
)
d1 <- as.data.table(d1)

d2 <- d1[!is.na(yieldt_mean) & !is.na(yieldc_mean)]

# ============================================================
# 2) Impute missing SD
# ============================================================

CVt_global <- mean(d2$yieldt_sd / d2$yieldt_mean, na.rm = TRUE)
CVc_global <- mean(d2$yieldc_sd / d2$yieldc_mean, na.rm = TRUE)

d2[is.na(yieldt_sd),
   yieldt_sd := yieldt_mean * 1.25 * CVt_global]

d2[is.na(yieldc_sd),
   yieldc_sd := yieldc_mean * 1.25 * CVc_global]

# ============================================================
# 3) Clean names & preprocessing
# ============================================================

setnames(d2, gsub("\\/", "_", gsub(" |\\(|\\)", "", names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

d2[, id := .I]

# ============================================================
# 4) Grouping variables
# ============================================================

d2[, Duration := cut(duration,
                     breaks = c(-Inf, 5, 10, Inf),
                     labels = c("<5", "5-10", ">10"))]

d2[, N_dose := cut(n_dose,
                   breaks = c(-Inf, 100, 200, Inf),
                   labels = c("<100", "100-200", ">200"))]

d2[, Crop_type := factor(crop_type,
                         levels = c("rice", "maize", "wheat"))]

d2[, Fertilizer_type := factor(of_type,
                               levels = c("Manure",
                                          "Compost",
                                          "Green manure"))]

# ============================================================
# 5) Effect size (ROM)
# ============================================================

es <- escalc(
  measure = "ROM",
  m1i = yieldt_mean, sd1i = yieldt_sd, n1i = replication,
  m2i = yieldc_mean, sd2i = yieldc_sd, n2i = replication,
  data = d2
)

d02 <- as.data.table(es)

d02[, effect_pct := (exp(yi) - 1) * 100]

# ============================================================
# 6) CV of final effect size
# ============================================================

group_vars <- c(
  "Crop_type",
  "N_dose",
  "Duration",
  "Fertilizer_type",
  "management"
)

cv_effect_list <- list()

for (g in group_vars) {
  for (lv in unique(d02[[g]])) {
    
    subdat <- d02[get(g) == lv]
    
    if (nrow(subdat) >= 2) {
      
      fit <- rma.mv(
        yi, vi,
        data = subdat,
        random = ~1 | id,
        method = "REML"
      )
      
      pooled_effect <- as.numeric((exp(fit$b) - 1) * 100)
      
      cv_effect <- sd(subdat$effect_pct, na.rm = TRUE) /
        abs(mean(subdat$effect_pct, na.rm = TRUE))
      
      cv_effect_list[[paste(g, lv, sep = "_")]] <- data.table(
        group = g,
        level = as.character(lv),
        pooled_effect_pct = pooled_effect,
        CV_effect = cv_effect,
        n_studies = nrow(subdat)
      )
    }
  }
}

cv_effect_final <- rbindlist(cv_effect_list, use.names = TRUE, fill = TRUE)

# ============================================================
# 7) Export
# ============================================================

out_path <- "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S3/CV_FinalEffectSize.xlsx"

write.xlsx(
  cv_effect_final,
  file = out_path,
  overwrite = TRUE
)

message("CV exported:", out_path)













# ============================================================
# Yield final version
# ============================================================

library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

# 1) Read data ------------------------------------------------
d1 <- read_xlsx(
  "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/organic_fertilizer_conghui.xlsx",
  sheet = 3
)
d1 <- as.data.table(d1)

d2 <- d1[!is.na(yieldt_mean) & !is.na(yieldc_mean)]

CVt <- mean(d2$yieldt_sd / d2$yieldt_mean, na.rm = TRUE)
d2[is.na(yieldt_sd), yieldt_sd := yieldt_mean * 1.25 * CVt]

CVc <- mean(d2$yieldc_sd / d2$yieldc_mean, na.rm = TRUE)
d2[is.na(yieldc_sd), yieldc_sd := yieldc_mean * 1.25 * CVc]

setnames(d2, gsub("\\/", "_", gsub(" |\\(|\\)", "", names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

# 2) Group variables -----------------------------------------
d2[, Duration := cut(duration,
                     breaks = c(-Inf, 5, 10, Inf),
                     labels = c("<5", "5-10", ">10"))]

d2[, N_dose := cut(n_dose,
                   breaks = c(-Inf, 100, 200, Inf),
                   labels = c("<100", "100-200", ">200"))]

d2[, Crop_type := factor(crop_type, levels = c("rice", "maize", "wheat"))]

d2[, Fertilizer_type := factor(of_type,
                               levels = c("Manure", "Compost", "Green manure"))]

# 3) Effect size ---------------------------------------------
es <- escalc(
  measure = "ROM",
  m1i = yieldt_mean, sd1i = yieldt_sd, n1i = replication,
  m2i = yieldc_mean, sd2i = yieldc_sd, n2i = replication,
  data = d2
)

d02 <- as.data.table(es)
d02[, id := .I]

# 4) Meta-analysis -------------------------------------------
out_list <- list()
group_vars <- c("Crop_type", "N_dose", "Duration", "Fertilizer_type", "management")

for (g in group_vars) {
  for (lv in unique(d02[[g]])) {
    subdat <- d02[get(g) == lv]
    if (nrow(subdat) >= 2) {
      fit <- rma.mv(yi, vi, data = subdat, random = ~1 | id, method = "REML")
      
      out_list[[paste(g, lv, sep = "_")]] <- data.table(
        group = g,
        level = as.character(lv),
        est  = as.numeric((exp(fit$b) - 1) * 100),
        cil  = as.numeric((exp(fit$ci.lb) - 1) * 100),
        ciu  = as.numeric((exp(fit$ci.ub) - 1) * 100),
        n    = fit$k,
        pval = fit$pval,
        type = "subgroup"
      )
      
      out_list[[paste(g, lv, "overall", sep = "_")]] <- data.table(
        group = g,
        level = as.character(lv),
        est  = as.numeric((exp(fit$b) - 1) * 100),
        cil  = as.numeric((exp(fit$ci.lb) - 1) * 100),
        ciu  = as.numeric((exp(fit$ci.ub) - 1) * 100),
        n    = fit$k,
        pval = fit$pval,
        type = "overall"
      )
    }
  }
}

out2 <- rbindlist(out_list, use.names = TRUE, fill = TRUE)

# 5) Background colors ----------------------------------------
group_colors <- c(
  "Crop_type" = "#B8CBD4",
  "N_dose" = "#D5DCC7",
  "Duration" = "#B8CBD4",
  "Fertilizer_type" = "#D5DCC7",
  "management" = "#B8CBD4"
)

out2[, bg_col := group_colors[group]]

# 6) Ordering -------------------------------------------------
out2[, level := trimws(level)]
out2[, level := gsub("–", "-", level)]

out2[, y_orig := {
  if (group[1] == "Duration") {
    ord <- c(">10", "5-10", "<5")
  } else if (group[1] == "N_dose") {
    ord <- c(">200", "100-200", "<100")
  } else if (group[1] == "Crop_type") {
    ord <- c("Rice", "Wheat", "Maize")
  } else if (group[1] == "management") {
    ord <- c("CF", "CFN 0-30", "CFN 30-60", "CFN 60-100", "OF")
  } else if (group[1] == "Fertilizer_type") {
    ord <- c("Compost", "Green manure", "Manure")
  } else {
    ord <- unique(level)
  }
  
  level_clean <- gsub("_", " ", level)
  level_clean[level_clean == "rice"] <- "Rice"
  level_clean[level_clean == "wheat"] <- "Wheat"
  level_clean[level_clean == "maize"] <- "Maize"
  
  ord <- ord[ord %in% level_clean]
  match(level_clean, ord)
}, by = group]

out2[, level := gsub("_", " ", level)]
out2[level == "rice", level := "Rice"]
out2[level == "wheat", level := "Wheat"]
out2[level == "maize", level := "Maize"]

# 7) Group rectangles ----------------------------------------
group_top_padding <- 0.7

group_rects <- out2[, .(
  ymin = min(y_orig) - 0.5,
  ymax = max(y_orig) + 0.5 + group_top_padding
), by = group][order(factor(group, levels = group_vars))]

group_rects[, shift := 0]

for (i in 2:nrow(group_rects)) {
  if (!is.na(group_rects$ymin[i]) && !is.na(group_rects$ymax[i - 1])) {
    if (group_rects$ymin[i] < group_rects$ymax[i - 1]) {
      shift <- group_rects$ymax[i - 1] - group_rects$ymin[i] + 0.05
      group_rects$ymin[i] <- group_rects$ymin[i] + shift
      group_rects$ymax[i] <- group_rects$ymax[i] + shift
      group_rects$shift[i] <- shift
    }
  }
}

out2 <- merge(out2, group_rects[, .(group, shift)], by = "group", all.x = TRUE)
out2[, y := y_orig + shift]
group_rects[, ylabel_y := ymax - group_top_padding / 2]
group_rects$group <- factor(group_rects$group, levels = group_vars)

# 8) Colors & significance -----------------------------------
group_point_colors <- c(
  "Crop_type" = "#FFB84D",
  "N_dose" = "#1f77b4",
  "Duration" = "#FFB84D",
  "Fertilizer_type" = "#1f77b4",
  "management" = "#FFB84D"
)

out2[, point_col := group_point_colors[group]]

out2[, sig_level := fifelse(pval < 0.01, "***",
                            fifelse(pval < 0.05, "**",
                                    fifelse(pval < 0.1, "*", "*")))]

# 9) Plot -----------------------------------------------------
group_label_map <- c(
  "Crop_type" = "Crop Type",
  "N_dose" = "N Dose",
  "Duration" = "Duration",
  "Fertilizer_type" = "OF type",
  "management" = "Management"
)

final_plot <- ggplot(out2, aes(y = y)) +
  geom_rect(
    data = group_rects,
    aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax,
        fill = group_colors[group]),
    inherit.aes = FALSE, alpha = 0.2
  ) +
  scale_fill_identity() +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_errorbarh(aes(xmin = cil, xmax = ciu, color = point_col), height = 0.25) +
  geom_point(aes(x = est, shape = sig_level, color = point_col), size = 3) +
  geom_text(aes(x = ciu + 2, y = y, label = sig_level),
            color = "black", family = "Times New Roman",
            size = 5, face = "bold") +
  geom_text(aes(x = -15, y = y, label = paste0("n=", n)),
            color = "black", family = "Times New Roman",
            hjust = 0, size = 4, inherit.aes = FALSE) +
  geom_text(
    data = group_rects,
    aes(x = Inf, y = ylabel_y,
        label = group_label_map[as.character(group)]),
    inherit.aes = FALSE,
    hjust = 1.05,
    size = 4,
    face = "bold"
  ) +
  scale_shape_manual(values = c("*" = 16, "**" = 17, "***" = 15)) +
  scale_color_identity() +
  labs(x = "Change of Yield (%)", y = NULL) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0)),
    breaks = out2$y,
    labels = out2$level
  ) +
  coord_cartesian(xlim = c(-15, 50)) +
  theme_minimal(base_family = "Times New Roman") +
  theme(
    axis.text.y = element_text(size = 12, face = "bold"),
    axis.text.x = element_text(size = 12),
    axis.title.x = element_text(size = 14),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = "none"
  )

ggsave(
  filename = "D:/BaiduNetdiskDownload/王聪慧/大数据-有机肥/paper1/附件图/S8/yield.png",
  plot = final_plot,
  width = 18,
  height = 18 * 8 / 7,
  units = "cm",
  dpi = 300
)