# yield
library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(yieldt_mean) & !is.na(yieldc_mean)]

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
d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)
out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "ns")))]
out2[, sig_level := factor(sig_level, levels = c("", "*", "**", "***"))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", show.legend=FALSE, fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.15, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"], aes(y=ciu, label=sig_level),
            size=8, fontface="bold", vjust=0) +
  labs(x=NULL, y="Effect size of Yield (%)") +
  geom_hline(yintercept=0, linetype="solid", color="black") +
  theme_minimal(base_size=13) +
  theme(
    axis.text.x = element_text(size=14, face="bold", angle=45, hjust=1),
    axis.text.y = element_text(size=14, face="bold"),
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_rect(color="black", fill=NA, size=1),
    axis.line.y = element_line(color="black", size=1)
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 4
ymax_rect <- 26.75
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom - 2.5

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf,
           ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black", size=1) +
  annotate("text", x=mean(seq_along(levels(out2$level))),
           y=(ymin_rect + ymax_rect)/2,
           label="Yield",
           fontface="bold", size=15, hjust=0.5) +
  geom_text(data=out2, aes(x=level, y=y_n, label=paste0("n=", n)),
            size=7.5, vjust=0) +
  coord_cartesian(clip = "off", ylim=c(-10,25)) +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size=24, face="bold"),
    axis.ticks = element_blank()
  )

final_plot <- final_plot +
  geom_text(data=out2[!is.na(n) & !is.na(level)],
            aes(x=level, y=y_n, label=paste0("n=", n)),
            size=7.5, vjust=0)

save_path <- "C:/Users/wangc/Desktop/yield.png"

ggsave(
  filename = save_path,
  plot = final_plot,
  width = 10,
  height = 8,
  dpi = 300
)

















library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(mwdt_mean) & !is.na(mwdc_mean)]

CVt <- mean(d2$mwdt_sd / d2$mwdt_mean, na.rm=TRUE)
d2[is.na(mwdt_sd), mwdt_sd := mwdt_mean * 1.25 * CVt]
CVc <- mean(d2$mwdc_sd / d2$mwdc_mean, na.rm=TRUE)
d2[is.na(mwdc_sd), mwdc_sd := mwdc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=mwdt_mean, sd1i=mwdt_sd, n1i=replication,
             m2i=mwdc_mean, sd2i=mwdc_sd, n2i=replication,
             data=d2)
d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)
out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "ns")))]
out2[, sig_level := factor(sig_level, levels = c("", "*", "**", "***"))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", show.legend=FALSE, fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.2, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"], aes(y=ciu, label=sig_level),
            size=8, fontface="bold", vjust=0) +
  labs(x=NULL, y="none") +
  geom_hline(yintercept=0, linetype="solid", color="black") +
  theme_minimal(base_size=13) +
  theme(
    axis.text.x = element_text(size=14, face="bold", angle=45, hjust=1),
    axis.text.y = element_text(size=14, face="bold"),
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_rect(color="black", fill=NA, size=1),
    axis.line.y = element_line(color="black", size=1)
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 8
ymax_rect <- 63.5
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom - 8

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf,
           ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black", size=1) +
  annotate("text", x=mean(seq_along(levels(out2$level))),
           y=(ymin_rect + ymax_rect)/2,
           label="MWD",
           fontface="bold", size=15, hjust=0.5, family="Arial") +
  geom_text(data=out2, aes(x=level, y=y_n, label=paste0("", n)),
            size=14, vjust=0, family="Arial") +
  coord_cartesian(clip = "off", ylim=c(-10,60)) +
  scale_y_continuous(
    labels = function(x) sprintf("%3d", x)
  ) +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size=40, face="bold", color="black", family="Arial"),
    axis.ticks = element_blank(),
    plot.margin = margin(0,0,0,10)
  )

final_plot <- final_plot +
  geom_text(data=out2[!is.na(n) & !is.na(level)],
            aes(x=level, y=y_n, label=paste0("", n)),
            size=14, vjust=0, family="Arial")

save_path <- "D:/BaiduNetdiskDownload/paper1/fig3/MWD.png"

ggsave(
  filename = save_path,
  plot = final_plot,
  width = 10,
  height = 8,
  dpi = 300
)






library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(bdt_mean) & !is.na(bdc_mean)]

CVt <- mean(d2$bdt_sd / d2$bdt_mean, na.rm=TRUE)
d2[is.na(bdt_sd), bdt_sd := bdt_mean * 1.25 * CVt]
CVc <- mean(d2$bdc_sd / d2$bdc_mean, na.rm=TRUE)
d2[is.na(bdc_sd), bdc_sd := bdc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=bdt_mean, sd1i=bdt_sd, n1i=replication,
             m2i=bdc_mean, sd2i=bdc_sd, n2i=replication,
             data=d2)
d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)
out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "ns")))]
out2[, sig_level := factor(sig_level, levels = c("", "*", "**", "***"))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", show.legend=FALSE, fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.2, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"], aes(y=ciu-6, label=sig_level),
            size=8, fontface="bold", vjust=0) +
  labs(x=NULL, y="Effect size of bd (%)") +
  geom_hline(yintercept=0, linetype="solid", color="black") +
  theme_minimal(base_size=13) +
  theme(
    axis.text.x = element_text(size=14, face="bold", angle=45, hjust=1),
    axis.text.y = element_text(size=14, face="bold"),
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_rect(color="black", fill=NA, size=1),
    axis.line.y = element_line(color="black", size=1)
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 3.5
ymax_rect <- 11.5
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom - 6.5

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf,
           ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black", size=1, family="Arial") +
  annotate("text", x=mean(seq_along(levels(out2$level))),
           y=(ymin_rect + ymax_rect)/2,
           label="BD",
           fontface="bold", size=15, hjust=0.5, family="Arial") +
  geom_text(data=out2, aes(x=level, y=y_n, label=paste0("", n)),
            size=14, vjust=0, color="black", family="Arial") +
  coord_cartesian(clip = "off", ylim=c(-20,10)) +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size=40, face="bold", color="black", family="Arial"),
    axis.ticks = element_blank(),
    plot.margin = margin(0,0,0,7)
  )

final_plot <- final_plot +
  geom_text(data=out2[!is.na(n) & !is.na(level)],
            aes(x=level, y=y_n, label=paste0("", n)),
            size=14, vjust=0, family="Arial")

save_path <- "D:/BaiduNetdiskDownload/paper1/fig3/BD.png"

ggsave(
  filename = save_path,
  plot = final_plot,
  width = 10,
  height = 8,
  dpi = 300
)










library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(pht_mean) & !is.na(phc_mean)]

CVt <- mean(d2$pht_sd / d2$pht_mean, na.rm=TRUE)
d2[is.na(pht_sd), pht_sd := pht_mean * 1.25 * CVt]
CVc <- mean(d2$phc_sd / d2$phc_mean, na.rm=TRUE)
d2[is.na(phc_sd), phc_sd := phc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=pht_mean, sd1i=pht_sd, n1i=replication,
             m2i=phc_mean, sd2i=phc_sd, n2i=replication,
             data=d2)
d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)
out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "ns")))]
out2[, sig_level := factor(sig_level, levels = c("", "*", "**", "***"))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", show.legend=FALSE, fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.2, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"], aes(y=cil-4, label=sig_level),
            size=8, fontface="bold", vjust=0) +
  labs(x=NULL, y="Effect size of ph (%)") +
  geom_hline(yintercept=0, linetype="solid", color="black") +
  theme_minimal(base_size=13) +
  theme(
    axis.text.x = element_text(size=14, face="bold", angle=45, hjust=1),
    axis.text.y = element_text(size=14, face="bold"),
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_rect(color="black", fill=NA, size=1),
    axis.line.y = element_line(color="black", size=1)
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 9
ymax_rect <- 28.8
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom - 4.9

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf,
           ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black", size=1) +
  annotate("text", x=mean(seq_along(levels(out2$level))),
           y=(ymin_rect + ymax_rect)/2,
           label="△pH",
           fontface="bold", size=15, hjust=0.5,
           family="Arial") +
  geom_text(data=out2, aes(x=level, y=y_n, label=paste0("", n)),
            size=14, vjust=0, color="black",
            family="Arial") +
  coord_cartesian(clip = "off", ylim=c(-50,25)) +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(
      size=40, face="bold", color="black",
      family="Arial"
    ),
    axis.ticks = element_blank(),
    plot.margin = margin(0,0,0,7)
  )

final_plot <- final_plot +
  geom_text(
    data=out2[!is.na(n) & !is.na(level)],
    aes(x=level, y=y_n, label=paste0("", n)),
    size=14, vjust=0, color="black",
    family="Arial"
  )

save_path <- "D:/BaiduNetdiskDownload/paper1/fig3/pH.png"

ggsave(
  filename = save_path,
  plot = final_plot,
  width = 10,
  height = 8,
  dpi = 300
)









library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(soct_mean) & !is.na(socc_mean)]

CVt <- mean(d2$soct_sd / d2$soct_mean, na.rm=TRUE)
d2[is.na(soct_sd), soct_sd := soct_mean * 1.25 * CVt]
CVc <- mean(d2$socc_sd / d2$socc_mean, na.rm=TRUE)
d2[is.na(socc_sd), socc_sd := socc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=soct_mean, sd1i=soct_sd, n1i=replication,
             m2i=socc_mean, sd2i=socc_sd, n2i=replication,
             data=d2)
d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)
out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "ns")))]
out2[, sig_level := factor(sig_level, levels = c("", "*", "**", "***"))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", show.legend=FALSE, fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.2, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"], aes(y=ciu, label=sig_level),
            size=8, fontface="bold", vjust=0) +
  labs(x=NULL, y="Effect size of soc (%)") +
  geom_hline(yintercept=0, linetype="solid", color="black") +
  theme_minimal(base_size=13) +
  theme(
    axis.text.x = element_text(size=14, face="bold", angle=45, hjust=1),
    axis.text.y = element_text(size=14, face="bold"),
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_rect(color="black", fill=NA, size=1),
    axis.line.y = element_line(color="black", size=1)
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 9.5
ymax_rect <- 64
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom - 18.6

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf,
           ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black", size=1) +
  annotate("text", x=mean(seq_along(levels(out2$level))),
           y=(ymin_rect + ymax_rect)/2,
           label="SOC",
           fontface="bold", size=15, hjust=0.5,
           family="Arial") +
  geom_text(data=out2, aes(x=level, y=y_n, label=paste0("", n)),
            size=14, vjust=0, color="black",
            family="Arial") +
  coord_cartesian(clip = "off", ylim=c(-20,60)) +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(
      size=40, face="bold", color="black",
      family="Arial"
    ),
    axis.ticks = element_blank(),
    plot.margin = margin(0,0,0,7)
  )

final_plot <- final_plot +
  geom_text(
    data=out2[!is.na(n) & !is.na(level)],
    aes(x=level, y=y_n, label=paste0("", n)),
    size=14, vjust=0, color="black",
    family="Arial"
  )

save_path <- "D:/BaiduNetdiskDownload/paper1/fig3/soc.png"

ggsave(
  filename = save_path,
  plot = final_plot,
  width = 10,
  height = 8,
  dpi = 300
)









library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(cnt_mean) & !is.na(cnc_mean)]

CVt <- mean(d2$cnt_sd / d2$cnt_mean, na.rm=TRUE)
d2[is.na(cnt_sd), cnt_sd := cnt_mean * 1.25 * CVt]
CVc <- mean(d2$cnc_sd / d2$cnc_mean, na.rm=TRUE)
d2[is.na(cnc_sd), cnc_sd := cnc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=cnt_mean, sd1i=cnt_sd, n1i=replication,
             m2i=cnc_mean, sd2i=cnc_sd, n2i=replication,
             data=d2)
d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)
out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "ns")))]
out2[, sig_level := factor(sig_level, levels = c("", "*", "**", "***"))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.15, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"], aes(y=ciu, label=sig_level),
            size=8, fontface="bold", vjust=0) +
  labs(x=NULL, y="Effect size of cn (%)") +
  geom_hline(yintercept=0) +
  theme_minimal(base_size=13)

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 3.6
ymax_rect <- 21.5
ymin_rect <- ymax_rect - rect_height
y_n <- y_panel_bottom - 8

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf, ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black") +
  annotate("text", x=mean(seq_along(levels(out2$level))),
           y=(ymin_rect+ymax_rect)/2, label="C:N", size=15) +
  geom_text(data=out2, aes(x=level, y=y_n, label=n), size=14) +
  coord_cartesian(clip="off", ylim=c(-10,20))

ggsave("D:/BaiduNetdiskDownload/paper1/fig3/CN.png",
       final_plot, width=10, height=8, dpi=300)





library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(tnt_mean) & !is.na(tnc_mean)]

CVt <- mean(d2$tnt_sd / d2$tnt_mean, na.rm=TRUE)
d2[is.na(tnt_sd), tnt_sd := tnt_mean * 1.25 * CVt]
CVc <- mean(d2$tnc_sd / d2$tnc_mean, na.rm=TRUE)
d2[is.na(tnc_sd), tnc_sd := tnc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=tnt_mean, sd1i=tnt_sd, n1i=replication,
             m2i=tnc_mean, sd2i=tnc_sd, n2i=replication,
             data=d2)
d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      level = as.character(lv),
      est = as.numeric((exp(fit$b)-1)*100)
    )
  }
}
out2 <- rbindlist(out_list)

ggplot(out2, aes(x=level, y=est)) +
  geom_col() +
  theme_minimal()

ggsave("D:/BaiduNetdiskDownload/paper1/fig3/TN.png",
       width=10, height=8, dpi=300)





library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(nh4t_mean) & !is.na(nh4c_mean)]

CVt <- mean(d2$nh4t_sd / d2$nh4t_mean, na.rm=TRUE)
d2[is.na(nh4t_sd), nh4t_sd := nh4t_mean * 1.25 * CVt]
CVc <- mean(d2$nh4c_sd / d2$nh4c_mean, na.rm=TRUE)
d2[is.na(nh4c_sd), nh4c_sd := nh4c_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=nh4t_mean, sd1i=nh4t_sd, n1i=replication,
             m2i=nh4c_mean, sd2i=nh4c_sd, n2i=replication,
             data=d2)
d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)
out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "ns")))]
out2[, sig_level := factor(sig_level, levels = c("", "*", "**", "***"))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black",
           show.legend=FALSE, fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu),
                width=0.15, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"],
            aes(y=ciu, label=sig_level),
            size=8, fontface="bold", vjust=0,
            family="Arial") +
  geom_hline(yintercept=0, linetype="solid", color="black") +
  theme_minimal(base_size=13, base_family="Arial") +
  theme(
    axis.text.x = element_text(size=14, face="bold",
                               angle=45, hjust=1,
                               family="Arial"),
    axis.text.y = element_text(size=20, face="bold",
                               family="Arial"),
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_rect(color="black", fill=NA, size=1),
    axis.line.y = element_line(color="black", size=1)
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 7.3
ymax_rect <- 53
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom - 5

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf,
           ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black", size=1) +
  annotate("text",
           x = mean(seq_along(levels(out2$level))),
           y = (ymin_rect + ymax_rect)/2,
           label = "NH\u2084\u207A-N",
           fontface = "bold",
           size = 15,
           hjust = 0.5,
           color = "black",
           family = "Arial") +
  geom_text(data=out2,
            aes(x=level, y=y_n, label=paste0("", n)),
            size=14, vjust=0,
            color="black",
            family="Arial") +
  coord_cartesian(clip="off", ylim=c(-10,50)) +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(
      size=40,
      face="bold",
      color="black",
      family="Arial"
    ),
    axis.ticks = element_blank(),
    plot.margin = margin(0,0,0,19)
  )

final_plot <- final_plot +
  geom_text(
    data = out2[!is.na(n) & !is.na(level)],
    aes(x=level, y=y_n, label=paste0("", n)),
    size=14, vjust=0,
    color="black",
    family="Arial"
  )

save_path <- "D:/BaiduNetdiskDownload/paper1/fig3/NH4.png"

ggsave(
  filename = save_path,
  plot = final_plot,
  width = 10,
  height = 8,
  dpi = 300
)



library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(no3t_mean) & !is.na(no3c_mean)]

CVt <- mean(d2$no3t_sd / d2$no3t_mean, na.rm=TRUE)
d2[is.na(no3t_sd), no3t_sd := no3t_mean * 1.25 * CVt]
CVc <- mean(d2$no3c_sd / d2$no3c_mean, na.rm=TRUE)
d2[is.na(no3c_sd), no3c_sd := no3c_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=no3t_mean, sd1i=no3t_sd, n1i=replication,
             m2i=no3c_mean, sd2i=no3c_sd, n2i=replication,
             data=d2)
d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)
out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "ns")))]
out2[, sig_level := factor(sig_level, levels = c("", "*", "**", "***"))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black",
           show.legend=FALSE, fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu),
                width=0.15, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"],
            aes(y=ciu, label=sig_level),
            size=8, fontface="bold", vjust=0,
            family="Arial") +
  geom_hline(yintercept=0, linetype="solid", color="black") +
  theme_minimal(base_size=13, base_family="Arial") +
  theme(
    axis.text.x = element_text(size=14, face="bold",
                               angle=45, hjust=1,
                               family="Arial"),
    axis.text.y = element_text(size=14, face="bold",
                               family="Arial"),
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_rect(color="black", fill=NA, size=1),
    axis.line.y = element_line(color="black", size=1)
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 20
ymax_rect <- 158
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom -10

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf,
           ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black", size=1) +
  annotate("text",
           x = mean(seq_along(levels(out2$level))),
           y = (ymin_rect + ymax_rect)/2,
           label = "NO\u2083\u207B-N",
           fontface = "bold",
           size = 15,
           hjust = 0.5,
           color = "black",
           family = "Arial") +
  geom_text(data=out2,
            aes(x=level, y=y_n, label=paste0("", n)),
            size=14, vjust=0,
            color="black",
            family="Arial") +
  coord_cartesian(clip="off", ylim=c(-20,150)) +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(
      size=40,
      face="bold",
      color="black",
      family="Arial"
    ),
    plot.margin = margin(0,0,0,0)
  )

final_plot <- final_plot +
  geom_text(
    data = out2[!is.na(n) & !is.na(level)],
    aes(x=level, y=y_n, label=paste0("", n)),
    size=14, vjust=0,
    color="black",
    family="Arial"
  )

save_path <- "D:/BaiduNetdiskDownload/paper1/fig3/NO3.png"

ggsave(
  filename = save_path,
  plot = final_plot,
  width = 10,
  height = 8,
  dpi = 300
)











library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(apt_mean) & !is.na(apc_mean)]

CVt <- mean(d2$apt_sd / d2$apt_mean, na.rm=TRUE)
d2[is.na(apt_sd), apt_sd := apt_mean * 1.25 * CVt]
CVc <- mean(d2$apc_sd / d2$apc_mean, na.rm=TRUE)
d2[is.na(apc_sd), apc_sd := apc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=apt_mean, sd1i=apt_sd, n1i=replication,
             m2i=apc_mean, sd2i=apc_sd, n2i=replication,
             data=d2)
d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)
out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "ns")))]
out2[, sig_level := factor(sig_level, levels = c("", "*", "**", "***"))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", show.legend=FALSE, fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.15, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"], aes(y=ciu, label=sig_level),
            size=8, fontface="bold", vjust=0, family="Arial") +
  geom_hline(yintercept=0, linetype="solid", color="black") +
  theme_minimal(base_size=13, base_family="Arial") +
  theme(
    axis.text.x = element_text(size=14, face="bold", angle=45, hjust=1, family="Arial"),
    axis.text.y = element_text(size=14, face="bold", family="Arial"),
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_rect(color="black", fill=NA, size=1),
    axis.line.y = element_line(color="black", size=1)
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 19.5
ymax_rect <- 158
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom -15

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf,
           ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black", size=1) +
  annotate("text", x=mean(seq_along(levels(out2$level))),
           y=(ymin_rect + ymax_rect)/2,
           label="AP",
           fontface="bold", size=15, hjust=0.5, color="black", family="Arial") +
  geom_text(data=out2, aes(x=level, y=y_n, label=paste0("", n)),
            size=14, vjust=0, color="black", family="Arial") +
  coord_cartesian(clip = "off", ylim=c(-20,150)) +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size=40, face="bold", color="black", family="Arial"),
    axis.ticks = element_blank(),
    plot.margin = margin(0,0,0,0)
  )

final_plot <- final_plot +
  geom_text(data=out2[!is.na(n) & !is.na(level)],
            aes(x=level, y=y_n, label=paste0("", n)),
            size=14, vjust=0, color="black", family="Arial")

ggsave(
  filename = "D:/BaiduNetdiskDownload/paper1/fig3/AP.png",
  plot = final_plot,
  width = 10,
  height = 8,
  dpi = 300
)



library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(akt_mean) & !is.na(akc_mean)]

CVt <- mean(d2$akt_sd / d2$akt_mean, na.rm = TRUE)
d2[is.na(akt_sd), akt_sd := akt_mean * 1.25 * CVt]

CVc <- mean(d2$akc_sd / d2$akc_mean, na.rm = TRUE)
d2[is.na(akc_sd), akc_sd := akc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(
  measure = "ROM",
  m1i = akt_mean, sd1i = akt_sd, n1i = replication,
  m2i = akc_mean, sd2i = akc_sd, n2i = replication,
  data = d2
)
d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data = subdat,
                  random = ~1 | id, method = "REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b) - 1) * 100),
      cil   = as.numeric((exp(fit$ci.lb) - 1) * 100),
      ciu   = as.numeric((exp(fit$ci.ub) - 1) * 100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names = TRUE, fill = TRUE)

fit_overall <- rma.mv(yi, vi, data = d02,
                      random = ~1 | id, method = "REML")

overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b) - 1) * 100),
  cil   = as.numeric((exp(fit_overall$ci.lb) - 1) * 100),
  ciu   = as.numeric((exp(fit_overall$ci.ub) - 1) * 100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)

out2 <- rbind(out2, overall, fill = TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(
  pval < 0.001, "***",
  fifelse(pval < 0.01, "**",
          fifelse(pval < 0.05, "*", "ns"))
)]

out2[, color := fifelse(
  level == "Overall", "#5870a1",
  fifelse(level == "OF", "#95b1ae",
          fifelse(level == "CFN_60-100", "#5870a1",
                  fifelse(level == "CFN_30-60", "#8da3d8",
                          fifelse(level == "CFN_0-30", "#334b49", "brown")))))
]

p <- ggplot(out2, aes(x = level, y = est)) +
  geom_col(width = 0.6, alpha = 0.8,
           color = "black", fill = I(out2$color)) +
  geom_errorbar(aes(ymin = cil, ymax = ciu),
                width = 0.15, linewidth = 0.8) +
  geom_text(
    data = out2[type == "subgroup"],
    aes(y = ciu, label = sig_level),
    size = 8,
    fontface = "bold",
    family = "Arial",
    vjust = 0
  ) +
  geom_hline(yintercept = 0, color = "black") +
  theme_minimal(base_size = 13, base_family = "Arial") +
  theme(
    axis.text.x = element_text(size = 14, face = "bold"),
    axis.text.y = element_text(size = 14, face = "bold"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
    axis.line.y = element_line(color = "black", linewidth = 1),
    legend.position = "none"
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 6.6
ymax_rect <- 47.75
ymin_rect <- ymax_rect - rect_height
y_n <- y_panel_bottom - 8.7

final_plot <- p +
  annotate(
    "rect",
    xmin = -Inf, xmax = Inf,
    ymin = ymin_rect, ymax = ymax_rect,
    fill = "#a5abbd", color = "black", linewidth = 1
  ) +
  annotate(
    "text",
    x = mean(seq_along(levels(out2$level))),
    y = (ymin_rect + ymax_rect) / 2,
    label = "AK",
    fontface = "bold",
    size = 15,
    family = "Arial"
  ) +
  geom_text(
    data = out2[!is.na(n) & !is.na(level)],
    aes(x = level, y = y_n, label = n),
    size = 14,
    family = "Arial"
  ) +
  coord_cartesian(clip = "off", ylim = c(-10, 45)) +
  scale_y_continuous(breaks = seq(0, 40, by = 20)) +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(
      size = 40,
      face = "bold",
      family = "Arial"
    ),
    axis.ticks = element_blank(),
    plot.margin = margin(0, 0, 0, 19)
  )

ggsave(
  filename = "D:/BaiduNetdiskDownload/paper1/fig3/AK.png",
  plot = final_plot,
  width = 10,
  height = 8,
  dpi = 300
)









library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx(
  'D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx',
  sheet = 3
)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(mbct_mean) & !is.na(mbcc_mean)]

CVt <- mean(d2$mbct_sd / d2$mbct_mean, na.rm = TRUE)
d2[is.na(mbct_sd), mbct_sd := mbct_mean * 1.25 * CVt]

CVc <- mean(d2$mbcc_sd / d2$mbcc_mean, na.rm = TRUE)
d2[is.na(mbcc_sd), mbcc_sd := mbcc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(
  measure = "ROM",
  m1i = mbct_mean, sd1i = mbct_sd, n1i = replication,
  m2i = mbcc_mean, sd2i = mbcc_sd, n2i = replication,
  data = d2
)
d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data = subdat, random = ~1 | id, method = "REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b) - 1) * 100),
      cil   = as.numeric((exp(fit$ci.lb) - 1) * 100),
      ciu   = as.numeric((exp(fit$ci.ub) - 1) * 100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names = TRUE, fill = TRUE)

fit_overall <- rma.mv(yi, vi, data = d02, random = ~1 | id, method = "REML")

overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b) - 1) * 100),
  cil   = as.numeric((exp(fit_overall$ci.lb) - 1) * 100),
  ciu   = as.numeric((exp(fit_overall$ci.ub) - 1) * 100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)
out2 <- rbind(out2, overall, fill = TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(
  pval < 0.001, "***",
  fifelse(pval < 0.01, "**",
          fifelse(pval < 0.05, "*", "ns"))
)]

out2[, color := fifelse(
  level == "Overall", "#5870a1",
  fifelse(level == "OF", "#95b1ae",
          fifelse(level == "CFN_60-100", "#5870a1",
                  fifelse(level == "CFN_30-60", "#8da3d8",
                          fifelse(level == "CFN_0-30", "#334b49", "brown")))))
]

p <- ggplot(out2, aes(x = level, y = est)) +
  geom_col(width = 0.6, alpha = 0.8, color = "black", fill = I(out2$color)) +
  geom_errorbar(aes(ymin = cil, ymax = ciu), width = 0.15, linewidth = 0.8) +
  geom_text(data = out2[type == "subgroup"], aes(y = ciu, label = sig_level),
            size = 8, fontface = "bold", family = "Arial", vjust = 0) +
  labs(x = NULL, y = "Effect size of mbc (%)") +
  geom_hline(yintercept = 0) +
  theme_minimal(base_size = 13, base_family = "Arial") +
  theme(panel.grid = element_blank(),
        panel.border = element_rect(color = "black", fill = NA),
        axis.line.y = element_line(color = "black"))

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 11
ymax_rect <- 84.5
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom - 8.5

final_plot <- p +
  annotate("rect", xmin = -Inf, xmax = Inf,
           ymin = ymin_rect, ymax = ymax_rect,
           fill = "#a5abbd", color = "black") +
  annotate("text",
           x = mean(seq_along(levels(out2$level))),
           y = (ymin_rect + ymax_rect) / 2,
           label = "MBC", fontface = "bold", size = 15, family = "Arial") +
  geom_text(data = out2[!is.na(n)],
            aes(x = level, y = y_n, label = paste0("", n)),
            size = 14, family = "Arial") +
  coord_cartesian(clip = "off", ylim = c(-10, 80)) +
  theme(axis.title = element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_text(size = 40, face = "bold"),
        axis.ticks = element_blank())

ggsave(
  "D:/BaiduNetdiskDownload/paper1/fig3/mbc.png",
  plot = final_plot, width = 10, height = 8, dpi = 300
)






library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx(
  'D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx',
  sheet = 3
)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(mbnt_mean) & !is.na(mbnc_mean)]

CVt <- mean(d2$mbnt_sd / d2$mbnt_mean, na.rm = TRUE)
d2[is.na(mbnt_sd), mbnt_sd := mbnt_mean * 1.25 * CVt]

CVc <- mean(d2$mbnc_sd / d2$mbnc_mean, na.rm = TRUE)
d2[is.na(mbnc_sd), mbnc_sd := mbnc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(
  measure = "ROM",
  m1i = mbnt_mean, sd1i = mbnt_sd, n1i = replication,
  m2i = mbnc_mean, sd2i = mbnc_sd, n2i = replication,
  data = d2
)
d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data = subdat, random = ~1 | id, method = "REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b) - 1) * 100),
      cil   = as.numeric((exp(fit$ci.lb) - 1) * 100),
      ciu   = as.numeric((exp(fit$ci.ub) - 1) * 100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names = TRUE, fill = TRUE)

fit_overall <- rma.mv(yi, vi, data = d02, random = ~1 | id, method = "REML")

overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b) - 1) * 100),
  cil   = as.numeric((exp(fit_overall$ci.lb) - 1) * 100),
  ciu   = as.numeric((exp(fit_overall$ci.ub) - 1) * 100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)
out2 <- rbind(out2, overall, fill = TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(
  pval < 0.001, "***",
  fifelse(pval < 0.01, "**",
          fifelse(pval < 0.05, "*", "ns"))
)]

out2[, color := fifelse(
  level == "Overall", "#5870a1",
  fifelse(level == "OF", "#95b1ae",
          fifelse(level == "CFN_60-100", "#5870a1",
                  fifelse(level == "CFN_30-60", "#8da3d8",
                          fifelse(level == "CFN_0-30", "#334b49", "brown")))))
]

p <- ggplot(out2, aes(x = level, y = est)) +
  geom_col(width = 0.6, alpha = 0.8, color = "black", fill = I(out2$color)) +
  geom_errorbar(aes(ymin = cil, ymax = ciu), width = 0.15) +
  geom_text(data = out2[type == "subgroup"], aes(y = ciu, label = sig_level),
            size = 8, fontface = "bold", family = "Arial") +
  labs(x = NULL, y = "Effect size of mbn (%)") +
  geom_hline(yintercept = 0) +
  theme_minimal(base_family = "Arial")

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

y_n <- y_panel_bottom - 7.9

final_plot <- p +
  annotate("rect", xmin = -Inf, xmax = Inf,
           ymin = 73.5, ymax = 84.5,
           fill = "#a5abbd", color = "black") +
  annotate("text",
           x = mean(seq_along(levels(out2$level))),
           y = 79,
           label = "MBN", fontface = "bold", size = 15, family = "Arial") +
  geom_text(data = out2[!is.na(n)],
            aes(x = level, y = y_n, label = paste0("", n)),
            size = 14, family = "Arial") +
  coord_cartesian(clip = "off", ylim = c(-10, 80)) +
  theme(axis.title = element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_text(size = 40, face = "bold"),
        axis.ticks = element_blank())

ggsave(
  "D:/BaiduNetdiskDownload/paper1/fig3/mbn.png",
  plot = final_plot, width = 10, height = 8, dpi = 300
)



library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(ureat_mean) & !is.na(ureac_mean)]

CVt <- mean(d2$ureat_sd / d2$ureat_mean, na.rm=TRUE)
d2[is.na(ureat_sd), ureat_sd := ureat_mean * 1.25 * CVt]

CVc <- mean(d2$ureac_sd / d2$ureac_mean, na.rm=TRUE)
d2[is.na(ureac_sd), ureac_sd := ureac_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=ureat_mean, sd1i=ureat_sd, n1i=replication,
             m2i=ureac_mean, sd2i=ureac_sd, n2i=replication,
             data=d2)

d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group="management",
      level=as.character(lv),
      est=as.numeric((exp(fit$b)-1)*100),
      cil=as.numeric((exp(fit$ci.lb)-1)*100),
      ciu=as.numeric((exp(fit$ci.ub)-1)*100),
      n=fit$k,
      pval=fit$pval,
      type="subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group="management",
  level="Overall",
  est=as.numeric((exp(fit_overall$b)-1)*100),
  cil=as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu=as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n=fit_overall$k,
  pval=fit_overall$pval,
  type="overall"
)
out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels=ord)

out2[, sig_level := fifelse(pval<0.001,"***",
                            fifelse(pval<0.01,"**",
                                    fifelse(pval<0.05,"*","ns")))]

out2[, color := fifelse(level=="Overall","#5870a1",
                        fifelse(level=="OF","#95b1ae",
                                fifelse(level=="CFN_60-100","#5870a1",
                                        fifelse(level=="CFN_30-60","#8da3d8",
                                                fifelse(level=="CFN_0-30","#334b49","brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.15) +
  geom_text(data=out2[type=="subgroup"], aes(y=ciu, label=sig_level),
            size=8, fontface="bold", family="Arial") +
  geom_hline(yintercept=0) +
  theme_minimal(base_family="Arial")

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf, ymin=50.2, ymax=58.2,
           fill="#a5abbd", color="black") +
  annotate("text",
           x=mean(seq_along(levels(out2$level))),
           y=54.2,
           label="URA",
           fontface="bold", size=15, family="Arial") +
  geom_text(data=out2[!is.na(n)],
            aes(x=level, y=y_panel_bottom-8.8, label=n),
            size=14, family="Arial") +
  coord_cartesian(clip="off", ylim=c(-10,55)) +
  theme(axis.title=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_text(size=40, face="bold"),
        axis.ticks=element_blank())

ggsave("D:/BaiduNetdiskDownload/paper1/fig3/Urea.png",
       plot=final_plot, width=10, height=8, dpi=300)





library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

windowsFonts(Arial = windowsFont("Arial"))

d1 <- read_xlsx("D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx", sheet=3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(dht_mean) & !is.na(dhc_mean)]

CVt <- mean(d2$dht_sd / d2$dht_mean, na.rm=TRUE)
d2[is.na(dht_sd), dht_sd := dht_mean * 1.25 * CVt]

CVc <- mean(d2$dhc_sd / d2$dhc_mean, na.rm=TRUE)
d2[is.na(dhc_sd), dhc_sd := dhc_mean * 1.25 * CVc]

setnames(d2, gsub("\\/","_", gsub(" |\\(|\\)", "", names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm=TRUE)]

es <- escalc(measure="ROM",
             m1i=dht_mean, sd1i=dht_sd, n1i=replication,
             m2i=dhc_mean, sd2i=dhc_sd, n2i=replication,
             data=d2)

d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management==lv]
  if (nrow(subdat)>=2) {
    fit <- rma.mv(yi,vi,data=subdat,random=~1|id,method="REML")
    out_list[[lv]] <- data.table(
      group="management",
      level=as.character(lv),
      est=as.numeric((exp(fit$b)-1)*100),
      cil=as.numeric((exp(fit$ci.lb)-1)*100),
      ciu=as.numeric((exp(fit$ci.ub)-1)*100),
      n=fit$k,
      pval=fit$pval,
      type="subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi,vi,data=d02,random=~1|id,method="REML")
overall <- data.table(
  group="management",
  level="Overall",
  est=as.numeric((exp(fit_overall$b)-1)*100),
  cil=as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu=as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n=fit_overall$k,
  pval=fit_overall$pval,
  type="overall"
)
out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels=ord)

out2[, sig_level := fifelse(pval<0.001,"***",
                            fifelse(pval<0.01,"**",
                                    fifelse(pval<0.05,"*","ns")))]

out2[, color := fifelse(level=="Overall","#5870a1",
                        fifelse(level=="OF","#95b1ae",
                                fifelse(level=="CFN_60-100","#5870a1",
                                        fifelse(level=="CFN_30-60","#8da3d8",
                                                fifelse(level=="CFN_0-30","#334b49","brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.15) +
  geom_text(data=out2[type=="subgroup"], aes(y=ciu, label=sig_level),
            size=8, fontface="bold", family="Arial") +
  geom_hline(yintercept=0) +
  theme_minimal(base_family="Arial")

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf, ymin=73.9, ymax=91.7,
           fill="#a5abbd", color="black") +
  annotate("text",
           x=mean(seq_along(levels(out2$level))),
           y=82.8,
           label="DEH",
           fontface="bold", size=15, family="Arial") +
  geom_text(data=out2[!is.na(n)],
            aes(x=level, y=y_panel_bottom-13, label=n),
            size=14, family="Arial") +
  coord_cartesian(clip="off", ylim=c(-50,85)) +
  theme(axis.title=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_text(size=40, face="bold"),
        axis.ticks=element_blank())

ggsave("D:/BaiduNetdiskDownload/paper1/fig3/Dehydrogenase.png",
       plot=final_plot, width=10, height=8, dpi=300)







library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

windowsFonts(Arial = windowsFont("Arial"))

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(phoht_mean) & !is.na(phohc_mean)]

CVt <- mean(d2$phoht_sd / d2$phoht_mean, na.rm=TRUE)
d2[is.na(phoht_sd), phoht_sd := phoht_mean * 1.25 * CVt]
CVc <- mean(d2$phohc_sd / d2$phohc_mean, na.rm=TRUE)
d2[is.na(phohc_sd), phohc_sd := phohc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=phoht_mean, sd1i=phoht_sd, n1i=replication,
             m2i=phohc_mean, sd2i=phohc_sd, n2i=replication,
             data=d2)
d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)
out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "ns")))]
out2[, sig_level := factor(sig_level, levels = c("", "*", "**", "***"))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", show.legend=FALSE, fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.15, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"], aes(y=ciu, label=sig_level),
            size=8, fontface="bold", vjust=0, family="Arial") +
  labs(x=NULL, y="Effect size of phoh (%)") +
  geom_hline(yintercept=0, linetype="solid", color="black") +
  theme_minimal(base_size=13, base_family = "Arial") +
  theme(
    axis.text.x = element_text(size=14, face="bold", angle=45, hjust=1),
    axis.text.y = element_text(size=14, face="bold"),
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_rect(color="black", fill=NA, size=1),
    axis.line.y = element_line(color="black", size=1)
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 9.2
ymax_rect <- 53.5
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom - 11.8

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf,
           ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black", size=1) +
  annotate("text", x=mean(seq_along(levels(out2$level))),
           y=(ymin_rect + ymax_rect)/2,
           label="ACP",
           fontface="bold", size=15, hjust=0.5, color="black", family="Arial") +
  geom_text(data=out2, aes(x=level, y=y_n, label=paste0("", n)),
            size=14, vjust=0, color="black", family="Arial") +
  coord_cartesian(clip = "off", ylim=c(-20,50)) +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size=40, face="bold", color="black", family="Arial"),
    axis.ticks = element_blank(),
    plot.margin = margin(0,0,0,7)
  ) +
  geom_text(data=out2[!is.na(n) & !is.na(level)],
            aes(x=level, y=y_n, label=paste0("", n)),
            size=14, vjust=0, color="black", family="Arial")

save_path <- "D:/BaiduNetdiskDownload/paper1/fig3/Acid_phosphatase.png"

ggsave(
  filename = save_path,
  plot = final_plot,
  width = 10,
  height = 8,
  dpi = 300
)










library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(phooht_mean) & !is.na(phoohc_mean)]

CVt <- mean(d2$phooht_sd / d2$phooht_mean, na.rm=TRUE)
d2[is.na(phooht_sd), phooht_sd := phooht_mean * 1.25 * CVt]

CVc <- mean(d2$phoohc_sd / d2$phoohc_mean, na.rm=TRUE)
d2[is.na(phoohc_sd), phoohc_sd := phoohc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=phooht_mean, sd1i=phooht_sd, n1i=replication,
             m2i=phoohc_mean, sd2i=phoohc_sd, n2i=replication,
             data=d2)

d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)

out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "")))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.15, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"], aes(y=ciu, label=sig_level),
            size=8, fontface="bold", vjust=0) +
  labs(x=NULL, y="Effect size of phooh (%)") +
  geom_hline(yintercept=0, color="black") +
  theme_minimal(base_size=13) +
  theme(
    axis.text.x = element_text(size=14, face="bold", angle=45, hjust=1),
    axis.text.y = element_text(size=14, face="bold"),
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_rect(color="black", fill=NA, size=1),
    axis.line.y = element_line(color="black", size=1)
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 28
ymax_rect <- 191.5
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom - 45

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf,
           ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black", size=1) +
  annotate("text",
           x=mean(seq_along(levels(out2$level))),
           y=(ymin_rect + ymax_rect)/2,
           label="ALP",
           fontface="bold",
           size=14,
           family="Arial") +
  geom_text(data=out2[!is.na(n) & !is.na(level)],
            aes(x=level, y=y_n, label=n),
            size=14,
            vjust=0,
            family="Arial") +
  coord_cartesian(clip = "off", ylim=c(-50,180)) +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size=40, face="bold", family="Arial"),
    axis.ticks = element_blank(),
    plot.margin = margin(0,0,0,0)
  )

save_path <- "D:/BaiduNetdiskDownload/paper1/fig3/Alkaline_phosphatase.png"

ggsave(
  filename = save_path,
  plot = final_plot,
  width = 10,
  height = 8,
  dpi = 300
)






library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(catt_mean) & !is.na(catc_mean)]

CVt <- mean(d2$catt_sd / d2$catt_mean, na.rm=TRUE)
d2[is.na(catt_sd), catt_sd := catt_mean * 1.25 * CVt]

CVc <- mean(d2$catc_sd / d2$catc_mean, na.rm=TRUE)
d2[is.na(catc_sd), catc_sd := catc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=catt_mean, sd1i=catt_sd, n1i=replication,
             m2i=catc_mean, sd2i=catc_sd, n2i=replication,
             data=d2)

d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)

out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "")))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.15, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"], aes(y=ciu, label=sig_level),
            size=8, fontface="bold", vjust=0) +
  labs(x=NULL, y="Effect size of cat (%)") +
  geom_hline(yintercept=0, color="black") +
  theme_minimal(base_size=13) +
  theme(
    axis.text.x = element_text(size=14, face="bold", angle=45, hjust=1),
    axis.text.y = element_text(size=14, face="bold"),
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_rect(color="black", fill=NA, size=1),
    axis.line.y = element_line(color="black", size=1)
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 7.5
ymax_rect <- 53
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom - 4.5

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf,
           ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black", size=1) +
  annotate("text",
           x=mean(seq_along(levels(out2$level))),
           y=(ymin_rect + ymax_rect)/2,
           label="CAT",
           fontface="bold",
           size=15,
           family="Arial") +
  geom_text(data=out2[!is.na(n) & !is.na(level)],
            aes(x=level, y=y_n, label=n),
            size=14,
            vjust=0,
            family="Arial") +
  coord_cartesian(clip = "off", ylim=c(-10,50)) +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size=40, face="bold", family="Arial"),
    axis.ticks = element_blank(),
    plot.margin = margin(0,0,0,17.5)
  )

ggsave("D:/BaiduNetdiskDownload/paper1/fig3/Catalase.png",
       final_plot, width=10, height=8, dpi=300)


library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(bgt_mean) & !is.na(bgc_mean)]

CVt <- mean(d2$bgt_sd / d2$bgt_mean, na.rm=TRUE)
d2[is.na(bgt_sd), bgt_sd := bgt_mean * 1.25 * CVt]

CVc <- mean(d2$bgc_sd / d2$bgc_mean, na.rm=TRUE)
d2[is.na(bgc_sd), bgc_sd := bgc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=bgt_mean, sd1i=bgt_sd, n1i=replication,
             m2i=bgc_mean, sd2i=bgc_sd, n2i=replication,
             data=d2)

d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)

out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "")))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.15, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"], aes(y=ciu, label=sig_level),
            size=8, fontface="bold", vjust=0) +
  labs(x=NULL, y="Effect size of bg (%)") +
  geom_hline(yintercept=0, color="black") +
  theme_minimal(base_size=13) +
  theme(
    axis.text.x = element_text(size=14, face="bold", angle=45, hjust=1),
    axis.text.y = element_text(size=14, face="bold"),
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_rect(color="black", fill=NA, size=1),
    axis.line.y = element_line(color="black", size=1)
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 13
ymax_rect <- 85
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom - 10

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf,
           ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black", size=1) +
  annotate("text",
           x=mean(seq_along(levels(out2$level))),
           y=(ymin_rect + ymax_rect)/2,
           label="βG",
           fontface="bold",
           size=15,
           family="Arial") +
  geom_text(data=out2[!is.na(n) & !is.na(level)],
            aes(x=level, y=y_n, label=n),
            size=14,
            vjust=0,
            family="Arial") +
  coord_cartesian(clip = "off", ylim=c(-28,80)) +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size=40, face="bold", family="Arial"),
    axis.ticks = element_blank(),
    plot.margin = margin(0,0,0,6.4)
  )

ggsave("D:/BaiduNetdiskDownload/paper1/fig3/β-glucosidase.png",
       final_plot, width=10, height=8, dpi=300)











library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(shannonbt_mean) & !is.na(shannonbc_mean)]

CVt <- mean(d2$shannonbt_sd / d2$shannonbt_mean, na.rm=TRUE)
d2[is.na(shannonbt_sd), shannonbt_sd := shannonbt_mean * 1.25 * CVt]

CVc <- mean(d2$shannonbc_sd / d2$shannonbc_mean, na.rm=TRUE)
d2[is.na(shannonbc_sd), shannonbc_sd := shannonbc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=shannonbt_mean, sd1i=shannonbt_sd, n1i=replication,
             m2i=shannonbc_mean, sd2i=shannonbc_sd, n2i=replication,
             data=d2)

d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)

out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "")))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.15, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"], aes(y=ciu, label=sig_level),
            size=8, fontface="bold", vjust=0) +
  geom_hline(yintercept=0, color="black") +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(color="black", fill=NA, size=1),
    axis.line.y = element_line(color="black", size=1)
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 3.7
ymax_rect <- 26.5
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom - 1.5

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf,
           ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black") +
  annotate("text",
           x=mean(seq_along(levels(out2$level))),
           y=(ymin_rect + ymax_rect)/2,
           label="S-B",
           fontface="bold",
           size=15,
           family="Arial") +
  geom_text(data=out2[!is.na(n)],
            aes(x=level, y=y_n, label=n),
            size=14,
            family="Arial") +
  coord_cartesian(clip="off", ylim=c(-5,25)) +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    plot.margin = margin(0,0,0,19)
  )

ggsave("D:/BaiduNetdiskDownload/paper1/fig3/Shannon_Bacteria.png",
       final_plot, width=10, height=8, dpi=300)




library(data.table)
library(readxl)
library(metafor)
library(ggplot2)
library(dplyr)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(shannonft_mean) & !is.na(shannonfc_mean)]

CVt <- mean(d2$shannonft_sd / d2$shannonft_mean, na.rm=TRUE)
d2[is.na(shannonft_sd), shannonft_sd := shannonft_mean * 1.25 * CVt]

CVc <- mean(d2$shannonfc_sd / d2$shannonfc_mean, na.rm=TRUE)
d2[is.na(shannonfc_sd), shannonfc_sd := shannonfc_mean * 1.25 * CVc]

setnames(d2, gsub('\\/','_', gsub(' |\\(|\\)', '', names(d2))))
setnames(d2, tolower(names(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose, na.rm = TRUE)]

es <- escalc(measure="ROM",
             m1i=shannonft_mean, sd1i=shannonft_sd, n1i=replication,
             m2i=shannonfc_mean, sd2i=shannonfc_sd, n2i=replication,
             data=d2)

d02 <- as.data.table(es)
d02[, id := .I]

out_list <- list()
for (lv in unique(d02$management)) {
  subdat <- d02[management == lv]
  if (nrow(subdat) >= 2) {
    fit <- rma.mv(yi, vi, data=subdat, random=~1|id, method="REML")
    out_list[[lv]] <- data.table(
      group = "management",
      level = as.character(lv),
      est   = as.numeric((exp(fit$b)-1)*100),
      cil   = as.numeric((exp(fit$ci.lb)-1)*100),
      ciu   = as.numeric((exp(fit$ci.ub)-1)*100),
      n     = fit$k,
      pval  = fit$pval,
      type  = "subgroup"
    )
  }
}
out2 <- rbindlist(out_list, use.names=TRUE, fill=TRUE)

fit_overall <- rma.mv(yi, vi, data=d02, random=~1|id, method="REML")
overall <- data.table(
  group = "management",
  level = "Overall",
  est   = as.numeric((exp(fit_overall$b)-1)*100),
  cil   = as.numeric((exp(fit_overall$ci.lb)-1)*100),
  ciu   = as.numeric((exp(fit_overall$ci.ub)-1)*100),
  n     = fit_overall$k,
  pval  = fit_overall$pval,
  type  = "overall"
)

out2 <- rbind(out2, overall, fill=TRUE)

ord <- c("Overall","OF","CFN_60-100","CFN_30-60","CFN_0-30","CF")
out2$level <- factor(out2$level, levels = ord)

out2[, sig_level := fifelse(pval < 0.001, "***",
                            fifelse(pval < 0.01,  "**",
                                    fifelse(pval < 0.05,  "*", "")))]

out2[, color := fifelse(level=="Overall", "#5870a1",
                        fifelse(level=="OF", "#95b1ae",
                                fifelse(level=="CFN_60-100", "#5870a1",
                                        fifelse(level=="CFN_30-60", "#8da3d8",
                                                fifelse(level=="CFN_0-30", "#334b49",
                                                        "brown")))))]

p <- ggplot(out2, aes(x=level, y=est)) +
  geom_col(width=0.6, alpha=0.8, color="black", fill=I(out2$color)) +
  geom_errorbar(aes(ymin=cil, ymax=ciu), width=0.15, linewidth=0.8) +
  geom_text(data=out2[type=="subgroup"], aes(y=ciu, label=sig_level),
            size=8, fontface="bold", vjust=0) +
  geom_hline(yintercept=0, color="black") +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(color="black", fill=NA, size=1),
    axis.line.y = element_line(color="black", size=1)
  )

gb <- ggplot_build(p)
y_panel_bottom <- gb$layout$panel_params[[1]]$y.range[1]

rect_height <- 10
ymax_rect <- 54
ymin_rect <- ymax_rect - rect_height

y_n <- y_panel_bottom - 14

final_plot <- p +
  annotate("rect", xmin=-Inf, xmax=Inf,
           ymin=ymin_rect, ymax=ymax_rect,
           fill="#a5abbd", color="black") +
  annotate("text",
           x=mean(seq_along(levels(out2$level))),
           y=(ymin_rect + ymax_rect)/2,
           label="S-F",
           fontface="bold",
           size=15,
           family="Arial") +
  geom_text(data=out2[!is.na(n)],
            aes(x=level, y=y_n, label=n),
            size=14,
            family="Arial") +
  coord_cartesian(clip="off", ylim=c(-30,50)) +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    plot.margin = margin(0,0,0,7)
  )

ggsave("D:/BaiduNetdiskDownload/paper1/fig3/Shannon_Fungi.png",
       final_plot, width=10, height=8, dpi=300)







library(cowplot)
library(ggplot2)
library(patchwork)

paths <- c(
  "D:/BaiduNetdiskDownload/paper1/fig3/MWD.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/BD.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/pH.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/soc.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/CN.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/TN.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/NH4.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/NO3.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/AP.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/AK.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/mbc.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/mbn.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/Urea.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/Dehydrogenase.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/Acid_phosphatase.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/Alkaline_phosphatase.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/Catalase.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/β-glucosidase.png",
  "D:/BaiduNetdiskDownload/paper1/fig3/Shannon (Bacteria).png",
  "D:/BaiduNetdiskDownload/paper1/fig3/Shannon (Fungi).png"
)

plots <- lapply(paths, function(p) {
  ggdraw() + draw_image(p) 
})

grid_plots <- wrap_plots(plots, ncol = 5, nrow = 4) &
  theme(plot.margin = margin(1, 0, -25, 0)) 

x_labels <- c("Overall", "OF", "CFN 60-100", "CFN 30-60", "CFN 0-30", "CF")

make_label_strip <- function(labels) {
  ggplot() +
    theme_void() +
    scale_x_continuous(limits = c(0.5, 6.5), breaks = 1:6, labels = labels) +
    geom_blank() +
    theme(
      axis.text.x = element_text(
        size = 7,
        angle = 45,
        color = "black",
        hjust = 1,
        vjust = 1,
        family = "Arial",
        face = "bold",
        margin = margin(t = -10, r = 0, b = 0, l = 0)
      ),
      plot.margin = margin(0, 0, 0, 0)
    )
}

label_strips <- replicate(5, make_label_strip(x_labels), simplify = FALSE)

labels_row <- wrap_plots(label_strips, ncol = 5) &
  theme(plot.margin = margin(-40, 0, 0, 0))

final_plot <- grid_plots / labels_row +
  plot_layout(heights = c(20, 1)) + 
  plot_annotation(
    title = "Meta-analysis of soil indicators",
    theme = theme(
      plot.title = element_text(
        size = 14,
        face = "bold",
        family = "Arial",
        hjust = 0.5,
        vjust = 0
      )
    )
  )

ggsave(
  filename = "D:/BaiduNetdiskDownload/paper1/fig3/Meta analysis of soil indicators.png",
  plot = final_plot,
  units = "cm",
  width = 17.9,
  height = 14,
  dpi = 300,
  bg = "white",
  device = "png"
)

message("Image saved.")