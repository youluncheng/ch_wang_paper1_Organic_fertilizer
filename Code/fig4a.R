# =======================================
# Multi-objective optimization script (NSGA-II clean version)
# =======================================

rm(list = ls())

# --- 1. Load required packages ---
required_pkgs <- c("readxl","dplyr","ggplot2","tidyr","scales","purrr","mgcv","splines","patchwork","cowplot","nsga2R")
new_pkgs <- required_pkgs[!(required_pkgs %in% installed.packages()[,"Package"])]
if(length(new_pkgs)) install.packages(new_pkgs)
invisible(lapply(required_pkgs, library, character.only = TRUE))

message("All packages loaded successfully.")

# --- 2. Parameters ---
data_path <- "D:/BaiduNetdiskDownload/your_path/organic_fertilizer.xlsx"
save_dir  <- "D:/BaiduNetdiskDownload/output/"
sheet_main <- 6
sheet_soil <- 5
sheet_ghg  <- 6
plot_base_size <- 14

loess_span <- 0.85
gam_k <- 6
spline_df <- 4
smooth_spline_df <- NULL

nsga_popSize <- 100
nsga_generations <- 50

target_crops <- list(
  maize = c("maize","Maize","玉米"),
  wheat = c("wheat","Wheat","小麦"),
  rice  = c("rice","Rice","水稻")
)

# --- 3. Utility functions ---
normalize_01 <- function(x){
  rng <- max(x, na.rm=TRUE) - min(x, na.rm=TRUE)
  if(rng == 0) return(rep(0.5, length(x)))
  (x - min(x, na.rm=TRUE)) / rng
}

compress_02_08 <- function(x){0.2 + 0.6 * x}

safe_normalize_01 <- function(x){
  if(all(is.na(x))) return(rep(NA_real_, length(x)))
  rng <- range(x, na.rm=TRUE)
  if(diff(rng) == 0) return(rep(0.5, length(x)))
  (x - rng[1]) / diff(rng)
}

safe_loess_predict <- function(x, y, x_new, span = loess_span){
  df <- data.frame(x = as.numeric(x), y = as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y), ]
  if(nrow(df) < 5) return(rep(NA_real_, length(x_new)))
  lo <- tryCatch(loess(y ~ x, data=df, span=span), error=function(e) NULL)
  if(is.null(lo)) return(rep(NA_real_, length(x_new)))
  pred <- tryCatch(predict(lo, newdata=data.frame(x=x_new)), error=function(e) rep(NA_real_, length(x_new)))
  pred[!is.finite(pred)] <- NA_real_
  pred
}

calc_r2 <- function(y_true, y_pred){
  ok <- is.finite(y_true) & is.finite(y_pred)
  if(sum(ok) < 2) return(NA_real_)
  ss_res <- sum((y_true[ok] - y_pred[ok])^2)
  ss_tot <- sum((y_true[ok] - mean(y_true[ok]))^2)
  if(ss_tot == 0) return(NA_real_)
  1 - ss_res/ss_tot
}

# --- 4. Model fitting ---
fit_best_model <- function(y, x, x_new, var_name="var"){
  df <- data.frame(x=as.numeric(x), y=as.numeric(y))
  df <- df[is.finite(df$x) & is.finite(df$y),]
  if(nrow(df)<5) return(list(pred=rep(NA,length(x_new))))
  
  models <- list(
    linear = lm(y~x, df),
    quadratic = lm(y~x+I(x^2), df)
  )
  
  r2 <- sapply(models, function(m) summary(m)$adj.r.squared)
  best <- names(which.max(r2))
  predict(models[[best]], newdata=data.frame(x=x_new))
}

# --- 5. Data loading ---
clean_df <- function(df){df %>% select(where(~!all(is.na(.))))}

df_main_all <- read_excel(data_path, sheet=sheet_main) %>% as.data.frame() %>% clean_df()
df_soil_all <- read_excel(data_path, sheet=sheet_soil) %>% as.data.frame() %>% clean_df()

# unify crop names
df_main_all <- df_main_all %>% mutate(crop_type = case_when(
  crop_type %in% target_crops$maize ~ "maize",
  crop_type %in% target_crops$wheat ~ "wheat",
  crop_type %in% target_crops$rice  ~ "rice",
  TRUE ~ as.character(crop_type)
))

# sequence
replacement_seq <- seq(min(df_main_all$replacement, na.rm=TRUE),
                       max(df_main_all$replacement, na.rm=TRUE),
                       length.out=200)

# --- 6. Core workflow ---
run_one_group <- function(df_main_sub){
  
  dfm <- df_main_sub %>%
    filter(yieldt_mean>0, yieldc_mean>0) %>%
    mutate(
      yield_effect = log(yieldt_mean/yieldc_mean),
      Profit = 0.52*(yieldt_mean-yieldc_mean),
      EH = 0.61*n_dose*replacement*0.01,
      HH = 0.49*n_dose*replacement*0.01,
      Climate = -0.12*n_dose*replacement*0.01
    )
  
  pred <- data.frame(replacement=replacement_seq)
  
  pred$Yield <- compress_02_08(safe_normalize_01(
    fit_best_model(dfm$yield_effect, dfm$replacement, replacement_seq)
  ))
  
  pred$Profit <- compress_02_08(safe_normalize_01(
    fit_best_model(dfm$Profit, dfm$replacement, replacement_seq)
  ))
  
  pred$EH <- compress_02_08(1-safe_normalize_01(
    fit_best_model(dfm$EH, dfm$replacement, replacement_seq)
  ))
  
  pred$HH <- compress_02_08(1-safe_normalize_01(
    fit_best_model(dfm$HH, dfm$replacement, replacement_seq)
  ))
  
  pred$Climate <- compress_02_08(1-safe_normalize_01(
    fit_best_model(dfm$Climate, dfm$replacement, replacement_seq)
  ))
  
  # NSGA-II
  obj_fun <- function(x){
    vals <- c(
      approx(pred$replacement, pred$Profit, xout=x)$y,
      approx(pred$replacement, pred$Yield, xout=x)$y,
      approx(pred$replacement, pred$EH, xout=x)$y,
      approx(pred$replacement, pred$HH, xout=x)$y,
      approx(pred$replacement, pred$Climate, xout=x)$y
    )
    -vals
  }
  
  res <- nsga2R(fn=obj_fun, varNo=1, objDim=5,
                lowerBounds=0, upperBounds=100,
                popSize=nsga_popSize,
                generations=nsga_generations)
  
  pareto <- -res$objectives
  xvals <- res$parameters
  
  best <- which.max(rowMeans(pareto))
  
  list(pred=pred,
       best_x=xvals[best],
       best_y=max(rowMeans(pareto)))
}

# --- 7. Run ---
for(crop in c("maize","wheat","rice")){
  
  df_sub <- df_main_all %>% filter(crop_type==crop)
  if(nrow(df_sub)==0) next
  
  res <- run_one_group(df_sub)
  pred <- res$pred
  
  p <- ggplot(pred, aes(replacement)) +
    geom_line(aes(y=Yield, color="Yield"), size=1) +
    geom_line(aes(y=Profit, color="Profit"), size=1) +
    geom_line(aes(y=EH, color="EH"), size=1) +
    geom_line(aes(y=HH, color="HH"), size=1) +
    geom_line(aes(y=Climate, color="Climate"), size=1) +
    geom_point(aes(x=res$best_x, y=res$best_y), size=3) +
    theme_minimal()
  
  ggsave(paste0(save_dir, crop, ".png"), p, width=5, height=5)
}

message("Finished.")




























# =========================================================================
# 3. Legend generation (compact layout + margins + width 10 cm)
# =========================================================================
message("Generating Legend (Compact + Margins)...")

library(ggplot2)
library(cowplot)
library(dplyr)
library(grid)
library(magick)

legend_rename_map <- c(
  "Multi Objective" = "Multi objective",
  "Profit"          = "Agronomic benefits",
  "Yield"           = "Crop yield",
  "Soil Health"     = "Soil health",
  "Climate"         = "Climate benefits",
  "EH"              = "Ecosystem benefits",
  "HH"              = "Human Health benefits"
)

indicator_colors <- c(
  Profit="#64A9D2", Yield="#1a4b79",
  EH="#843842", HH="#C54A5B", Climate="#ffedcb",
  `Soil Health`="#4b7a81", `Multi Objective`="#EB8D21"
)

indicator_linetypes <- c(
  Profit="dashed", Yield="dashed",
  EH="dashed", HH="dashed", Climate="dashed",
  `Soil Health`="dashed", `Multi Objective`="solid"
)

theme_common <- theme_minimal(base_size = 14) +
  theme(
    text = element_text(family = "Arial"),
    legend.title = element_blank(),
    legend.text = element_text(size = 24),
    legend.key.width = unit(3, "cm"),
    legend.position = "bottom",
    legend.justification = "right",
    legend.box.margin = margin(0, 2, 0, 0, unit = "cm"),
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    rect = element_blank(),
    plot.margin = margin(0,0,0,0)
  )

dummy_data <- data.frame(
  x = 1, y = 1,
  Indicator = factor(names(legend_rename_map), levels = names(legend_rename_map))
)

make_side_legend <- function(items) {
  dat <- dummy_data %>% filter(Indicator %in% items)
  dat$Indicator <- factor(dat$Indicator, levels = items)
  
  p <- ggplot(dat, aes(x=x, y=y, color=Indicator, linetype=Indicator)) +
    geom_line(size = 3) +
    scale_color_manual(values = indicator_colors, labels = legend_rename_map) +
    scale_linetype_manual(values = indicator_linetypes, labels = legend_rename_map) +
    theme_common +
    theme(
      legend.spacing.y = unit(0.8, 'cm'),
      legend.key.height = unit(1.0, 'cm')
    ) +
    guides(
      color = guide_legend(ncol = 1),
      linetype = guide_legend(ncol = 1)
    )
  
  get_legend(p)
}

legend_left_grob  <- make_side_legend(c("Profit", "Yield", "Soil Health"))
legend_right_grob <- make_side_legend(c("HH", "EH", "Climate"))

dat_center <- dummy_data %>% filter(Indicator == "Multi Objective")

p_center <- ggplot(dat_center, aes(x=x, y=y, color=Indicator, linetype=Indicator)) +
  geom_line(size = 3) +
  scale_color_manual(values = indicator_colors, labels = legend_rename_map) +
  scale_linetype_manual(values = indicator_linetypes, labels = legend_rename_map) +
  theme_common +
  theme(
    legend.text.align = 0.5,
    legend.key.height = unit(1.0, 'cm')
  )

legend_center_grob <- get_legend(p_center)

final_legend_tight <- ggdraw() +
  draw_grob(legend_left_grob,  x = 0.2,  y = 0, width = 0.3, height = 1) +
  draw_grob(legend_center_grob, x = 0.45, y = 0.05, width = 0.25, height = 1) +
  draw_grob(legend_right_grob, x = 0.7,  y = 0, width = 0.3, height = 1)

temp_file  <- paste0(save_dir, "Legend_Temp.png")
final_file <- paste0(save_dir, "legend.png")

ggsave(temp_file, final_legend_tight, width = 16, height = 3.5, dpi = 600, bg = "white")

img <- image_read(temp_file)
img <- image_trim(img)
img <- image_border(img, "white", "800x0")
img <- image_resize(img, "2362x")

image_write(img, final_file, density = "600x600")

if(file.exists(temp_file)) file.remove(temp_file)

message("Legend generated")

# =========================================================================
# Image combine (horizontal)
# =========================================================================
library(magick)

img_maize <- image_trim(image_read(path_maize))
img_rice  <- image_trim(image_read(path_rice))

h <- image_info(img_maize)$height
spacer <- image_blank(width = 50, height = h, color = "white")

img <- image_append(c(img_maize, spacer, img_rice))
img <- image_border(img, "white", "100x0")
img <- image_resize(img, "2362x")

image_write(img, output_path, density = "600x600")

# =========================================================================
# Final vertical layout
# =========================================================================
img_11     <- image_trim(image_read(path_11))
img_legend <- image_read(path_legend)
img_22     <- image_trim(image_read(path_22))

temp_width <- 2500

img_11     <- image_resize(img_11, paste0(temp_width, "x"))
img_legend <- image_resize(img_legend, paste0(temp_width, "x"))
img_22     <- image_resize(img_22, paste0(temp_width, "x"))

spacer <- image_blank(width = temp_width, height = 150, color = "white")

img <- image_append(c(img_11, spacer, img_legend, spacer, img_22), stack = TRUE)

img <- image_annotate(
  img, "",
  size = 110,
  font = "Arial",
  weight = "bold",
  color = "black",
  gravity = "northwest",
  location = "-10-10"
)

img <- image_border(img, "white", "150x150")
img <- image_resize(img, "2362x")

image_write(img, output_path, density = "600x600")

message("Final figure generated")




















