

library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)
library(cowplot)
library(grid)

x_range <- c(-50, 80)
n_bins <- 120
binned_breaks <- c(-Inf, 2, 5, 10, 20, Inf)
binned_labels <- c("≤2", "2–5", "5–10", "10–20", ">20")
binned_sizes  <- c(3.5, 6, 8.5, 11, 13.5, 16)
shift_sub <- 0.40  
bg_pad <- 0.5      
save_dir <- "D:/BaiduNetdiskDownload/paper1/fig2/"
if(!dir.exists(save_dir)) dir.create(save_dir, recursive = TRUE)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(yieldt_mean) & !is.na(yieldc_mean)]
CVt <- mean(d2$yieldt_sd / d2$yieldt_mean, na.rm = TRUE)
d2[is.na(yieldt_sd), yieldt_sd := yieldt_mean * 1.25 * CVt]
CVc <- mean(d2$yieldc_sd / d2$yieldc_mean, na.rm = TRUE)
d2[is.na(yieldc_sd), yieldc_sd := yieldc_mean * 1.25 * CVc]
setnames(d2, gsub('\\/', '_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))
d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]
d2[, Duration := cut(duration, breaks = c(-Inf, 5, 10, Inf), labels = c("<5", "5-10", ">10"))]
d2[, N_dose := cut(n_dose, breaks = c(-Inf, 100, 200, Inf), labels = c("<100", "100-200", ">200"))]
d2[, Crop_type := factor(crop_type, levels = c("rice", "maize", "wheat"))]
d2[, Fertilizer_type := factor(of_type, levels = c("Manure", "Compost", "Green manure"))]

es <- escalc(measure = "ROM",
             m1i = yieldt_mean, sd1i = yieldt_sd, n1i = replication,
             m2i = yieldc_mean, sd2i = yieldc_sd, n2i = replication,
             data = d2)
d02 <- as.data.table(es)
d02[, id := .I]
d02[, yield_change := ((yieldt_mean - yieldc_mean) / yieldc_mean) * 100]

group_vars <- c("Crop Type", "N Dose", "Duration", "Fertilizer Type")
group_map <- list("Crop Type" = "Crop_type", "N Dose" = "N_dose",
                  "Duration" = "Duration", "Fertilizer Type" = "Fertilizer_type")

unique_managements <- unique(d02$management)
mgmt_label_map <- c("OF" = "OF", "CFN_60-100" = "CFN 60–100",
                    "CFN_30-60"  = "CFN 30–60", "CFN_0-30" = "CF 0–30",
                    "CF" = "CF")

p_color_new <- ggplot(
  data.frame(x = seq(x_range[1], x_range[2], length.out = 200), y = 1),
  aes(x = x, y = y, fill = x)
) +
  geom_tile() +
  scale_fill_gradientn(
    colors = c("#1A5672","#30799B","#A9C8D6",
               "#FAF8B8","#FC9272","#DE2D26","#67000D"),
    limits = x_range,
    name = "Yield Change (%)",
    guide = guide_colorbar(
      direction = "horizontal",
      title.position = "top",
      barwidth = unit(16, "cm"),
      barheight = unit(1.4, "cm"),
      title.hjust = 0.5
    )
  ) +
  theme_void() +
  theme(
    legend.position = "bottom",
    legend.title = element_text(
      size = 30, face = "bold", color = "black", family = "Arial" 
    ),
    legend.text = element_text(
      size = 28, face = "bold", color = "black", family = "Arial"  
    ),
    legend.background = element_blank(),
    plot.background   = element_blank()
  )

legend_color_new <- get_legend(p_color_new)

ggsave(
  paste0(save_dir, "legend_color_horizontal_new.png"),
  legend_color_new,
  width = 14, height = 3, dpi = 600,
  bg = "transparent"   
)

dummy_size <- data.table(
  x = 1:length(binned_labels),
  y = 1,
  density_bin = factor(binned_labels, levels = binned_labels)
)

p_size_new <- ggplot(dummy_size, aes(x = x, y = y, size = density_bin)) +
  geom_point(color = "gray50") +
  scale_size_manual(values = setNames(binned_sizes, binned_labels), name = "") +
  theme_void() +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 18, face = "bold",family = "Arial"), 
    legend.text  = element_text(size = 16, family = "Arial"),                
    legend.background = element_blank(), 
    plot.background = element_blank()
  )

legend_size_new <- get_legend(p_size_new)

ggsave(
  paste0(save_dir, "legend_density.png"),
  legend_size_new,
  width = 5, height = 3, dpi = 600,
  bg = "transparent"
)

for(mgmt in unique_managements){
  cat("Processing:", mgmt, "\n")
  d_mgmt <- d02[management == mgmt]
  if(nrow(d_mgmt) < 2) next
  mgmt_label <- ifelse(mgmt %in% names(mgmt_label_map), mgmt_label_map[[mgmt]], mgmt)
  
  out_list <- list(); raw_list <- list()
  for(g in group_vars){
    col <- group_map[[g]]
    for(lv in unique(d_mgmt[[col]])){
      subdat <- d_mgmt[get(col) == lv]
      if(nrow(subdat) < 2) next
      fit <- tryCatch(rma.mv(yi, vi, data=subdat, random=~1|id, method="REML"), error=function(e) NULL)
      if(is.null(fit)) next
      out_list[[paste(g, lv)]] <- data.table(
        group=g, level=as.character(lv),
        est = as.numeric((exp(fit$b)-1)*100),
        cil = as.numeric((exp(fit$ci.lb)-1)*100),
        ciu = as.numeric((exp(fit$ci.ub)-1)*100),
        n = fit$k, type="subgroup"
      )
      raw_list[[paste(g, lv)]] <- subdat[, .(group=g, level=as.character(lv), yield_change)]
    }
  }
  
  fit_overall <- tryCatch(rma.mv(yi, vi, data=d_mgmt, random=~1|id, method="REML"), error=function(e) NULL)
  if(!is.null(fit_overall)){
    out_list[["Overall"]] <- data.table(
      group="Overall", level="Overall",
      est = as.numeric((exp(fit_overall$b)-1)*100),
      cil = as.numeric((exp(fit_overall$ci.lb)-1)*100),
      ciu = as.numeric((exp(fit_overall$ci.ub)-1)*100),
      n = fit_overall$k, type="overall"
    )
  }
  
  out_mgmt <- rbindlist(out_list, fill=TRUE)
  raw_data <- if(length(raw_list)>0) rbindlist(raw_list, fill=TRUE) else data.table(group=character(), level=character(), yield_change=numeric())
  
  x_levels <- c("Overall","rice","maize","wheat","<100","100-200",">200","<5","5-10",">10","Manure","Compost","Green manure")
  x_levels <- x_levels[x_levels %in% out_mgmt$level]
  out_mgmt[, level := factor(level, levels=x_levels)]
  out_mgmt[, xpos := match(level, x_levels)]
  if(nrow(raw_data)>0) raw_data[, xpos := match(level, x_levels)]
  
  label_df <- data.table()
  if(mgmt_label=="CF"){
    label_df <- out_mgmt[level!="Overall", .(
      xpos = xpos-0.1,
      ypos = x_range[1] + diff(x_range)*0.01,
      label = level
    )]
  }
  
  bin_breaks <- seq(x_range[1], x_range[2], length.out=n_bins+1)
  if(nrow(raw_data)>0){
    raw_binned <- raw_data[, .(bin=cut(yield_change, breaks=bin_breaks, include.lowest=TRUE)), by=.(group, level, yield_change, xpos)]
    raw_density <- raw_binned[, .(mean_effect=mean(yield_change), density=.N), by=.(group, level, bin, xpos)]
    raw_density[, density_bin := cut(density, breaks=binned_breaks, labels=binned_labels, include.lowest=TRUE)]
  } else raw_density <- data.table()
  
  gp_pos <- out_mgmt[level!="Overall", .(xmin=min(xpos)-bg_pad*1.2, xmax=max(xpos)+bg_pad*1.2), by=group]
  if(nrow(gp_pos)>0){
    gp_pos[, xmid := (xmin+xmax)/2]
    gp_pos[, bg_color := c("#F2F2F2","#E4EEEE")[((seq_len(.N)-1)%%2)+1]]
  } else gp_pos <- data.table(group=character(), xmin=numeric(), xmax=numeric(), xmid=numeric(), bg_color=character())
  
  gp_pos_label <- copy(gp_pos)
  if(mgmt_label!="OF") gp_pos_label[, group:=""]
  
  color_scale <- scale_color_gradientn(
    colors = c("#1A5672","#30799B","#A9C8D6","#FAF8B8","#FC9272","#DE2D26","#67000D"),
    values = rescale(c(x_range[1], x_range[1]*0.6, x_range[1]*0.3, 0, x_range[2]*0.3, x_range[2]*0.6, x_range[2])),
    limits=x_range
  )
  
  subplot <- ggplot() +
    geom_rect(data=gp_pos, aes(xmin=xmin, xmax=xmax, ymin=-Inf, ymax=Inf, fill=bg_color), alpha=0.25) +
    scale_fill_identity() +
    geom_text(data=gp_pos_label, aes(x=xmid, y=x_range[2]+diff(x_range)*0.06, label=group),
              size=14, fontface="bold", family = "Arial") + # ★ Arial
    
    {if(nrow(raw_density)>0) geom_point(
      data=raw_density,
      aes(x=xpos+shift_sub, y=mean_effect, color=mean_effect, size=density_bin),
      alpha=0.6
    )} +
    
    scale_size_manual(values=setNames(binned_sizes, binned_labels)) +
    scale_color_gradientn(
      colors = c("#1A5672","#30799B","#A9C8D6","#FAF8B8","#FC9272","#DE2D26","#67000D"),
      values = rescale(c(x_range[1], x_range[1]*0.6, x_range[1]*0.3, 0,
                         x_range[2]*0.3, x_range[2]*0.6, x_range[2])),
      limits=x_range
    ) +
    
    guides(color = "none", fill = "none", size = "none") +
    
    geom_segment(data=out_mgmt[level!="Overall"],
                 aes(x=xpos+shift_sub, xend=xpos+shift_sub, y=cil, yend=ciu),
                 linewidth=1) +
    geom_point(data=out_mgmt[level!="Overall"],
               aes(x=xpos+shift_sub, y=est),
               color=ifelse(out_mgmt[level!="Overall"]$est<0,"#247F9A","#9A2437"),
               size=7, shape=16) +
    
    # overall
    geom_segment(data=out_mgmt[level=="Overall"],
                 aes(x=xpos, xend=xpos, y=cil, yend=ciu),
                 linewidth=1.6, color="black") +
    geom_point(data=out_mgmt[level=="Overall"],
               aes(x=xpos, y=est),
               size=14, shape=18, color="black") +
    geom_text(data=out_mgmt[level=="Overall"],
              aes(x=xpos, y=est, label=sprintf("%.1f", est)),
              nudge_y=6, size=12, fontface="bold", family = "Arial") + 
    
    {if(nrow(label_df)>0) geom_text(
      data=label_df,
      aes(x=xpos, y=ypos, label=label),
      size=12, fontface="bold", angle=65, hjust=0, family = "Arial" 
    )} +
    
    geom_hline(yintercept=0, linetype="dashed") +
    
    scale_x_continuous(
      limits=c(0.5, max(out_mgmt$xpos)+1+shift_sub),
      breaks=out_mgmt$xpos,
      labels=rep("", length(out_mgmt$xpos)),
      expand=c(0,0)
    ) +
    scale_y_continuous(
      limits=c(x_range[1], x_range[2]+diff(x_range)*0.12),
      expand=c(0,0)
    ) +
    
    labs(x=NULL) +
    theme_minimal(base_size=16) +
    theme(
      panel.grid=element_blank(),
      plot.margin=unit(c(1,1,1,1),"lines"),
      axis.title.y=element_blank(),
      axis.title.x=element_blank(),
      axis.text.y=element_text(color="black", size=32, family = "Arial"), 
      legend.position = "none"  
    )
  
  save_dir <- "D:/BaiduNetdiskDownload/paper1/fig2/"
  if(!dir.exists(save_dir)) dir.create(save_dir, recursive = TRUE)
  ggsave(
    paste0(save_dir, gsub(" ","_",mgmt), ".png"),
    subplot,
    width = 16,
    height = 8,
    dpi = 300
  )
  cat("Saved:", paste0(save_dir, gsub(" ","_",mgmt), ".png"), "\n")
}
















library(cowplot)
library(ggplot2)
library(png)
library(grid)

save_dir <- "D:/BaiduNetdiskDownload/paper1/fig2/"
mgmt_list <- c("OF", "CFN_60-100", "CFN_30-60", "CFN_0-30", "CF")
labels <- c("OF", "CFN 60-100", "CFN 30-60", "CFN 0-30", "CF")

legend_density <- ggdraw() +
  draw_image(
    paste0(save_dir, "legend_density.png"),
    interpolate = TRUE
  ) +
  theme(
    plot.background = element_rect(fill = NA, colour = NA),
    plot.margin = margin(0,0,0,0)
  )

legend_color <- ggdraw() +
  draw_image(
    paste0(save_dir, "legend_color_horizontal_new.png"),
    interpolate = TRUE
  ) +
  theme(
    plot.background = element_rect(fill = NA, colour = NA),
    plot.margin = margin(0,0,0,0)
  )

main_plots <- lapply(1:length(mgmt_list), function(i){
  mgmt <- mgmt_list[i]
  label <- labels[i]
  
  plot <- ggdraw() + 
    draw_image(paste0(save_dir, mgmt, ".png")) +
    annotate("text", x = 0.87, y = 1.05, label = label, size = 9, hjust = 1, vjust = 1, fontface = "bold", color = "black")
  
  return(plot)
})

main_column <- plot_grid(
  plotlist = main_plots,
  ncol = 1,
  align = "v",
  rel_heights = rep(1, 5)
)

final_plot <- ggdraw() +
  draw_plot(legend_density, x = 0, y = 0.82, width = 1, height = 0.15) +
  draw_plot(main_column, x = 0, y = 0.05, width = 1, height = 0.83) +
  draw_plot(legend_color, x = 0, y = -0.0375, width = 1, height = 0.12)

save_path <- paste0(save_dir, "总.png")
ggsave(save_path, final_plot, width = 10, height = 26, dpi = 300, bg = "transparent")

cat("Saved:", save_path, "\n")