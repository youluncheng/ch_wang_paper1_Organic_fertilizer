library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx("D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx", sheet = 3)
d1 <- as.data.table(d1)

d2 <- d1[!is.na(mwdt_mean) & !is.na(mwdc_mean)]

CVt <- mean(d2$mwdt_sd / d2$mwdt_mean, na.rm = TRUE)
d2[is.na(mwdt_sd), mwdt_sd := mwdt_mean * 1.25 * CVt]

CVc <- mean(d2$mwdc_sd / d2$mwdc_mean, na.rm = TRUE)
d2[is.na(mwdc_sd), mwdc_sd := mwdc_mean * 1.25 * CVc]

d02 <- escalc(
  measure = "ROM",
  m1i = mwdt_mean, sd1i = mwdt_sd, n1i = replication,
  m2i = mwdc_mean, sd2i = mwdc_sd, n2i = replication,
  data = d2
)
d02 <- as.data.table(d02)

fit_all <- rma(yi, vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5, 5, 4, 2))

x_min <- min(d02$yi, na.rm = TRUE)
x_max <- max(d02$yi, na.rm = TRUE)
x_pad <- 0.05 * (x_max - x_min)
x_lim <- c(x_min - x_pad, x_max + x_pad)

y_min <- 0
y_max <- max(sqrt(d02$vi), na.rm = TRUE)
y_pad <- 0.05 * (y_max - y_min)
y_lim <- c(y_min, y_max + y_pad)

x_at <- seq(x_lim[1], x_lim[2], length.out = 5)
y_at <- seq(y_lim[1], y_lim[2], length.out = 5)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = "Funnel Plot-MWD",
  cex.main = 2.4, font.main = 2,
  cex.lab = 2.2, font.lab = 1,
  col = "black", pch = 16,
  shade = FALSE, legend = FALSE,
  xlim = x_lim, ylim = y_lim,
  xaxt = "n", yaxt = "n"
)

axis(1, at = x_at, labels = round(x_at, 2), cex.axis = 1.8, font = 1, family = "Times New Roman")
axis(2, at = y_at, labels = round(y_at, 2), cex.axis = 1.8, font = 1, family = "Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2] - usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4] - usr[3])

line_height <- 0.07 * (usr[4] - usr[3])

text(
  x = x_left,
  y = y_bottom + 2 * line_height,
  labels = paste("Egger's test: p =", signif(egger_res$pval, 4)),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + line_height,
  labels = "Rosenberg's fail-safe number:",
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom,
  labels = paste0(
    "N=", fsn_res$fsn,
    "   P < ", ifelse(fsn_res$pval < 0.0001, "0.0001", signif(fsn_res$pval, 4))
  ),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

box(lwd = 1.5, col = "black")

dev.off()

canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/MWD.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("Saved to:", output_path, "\n")


library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx("D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx", sheet = 3)
d1 <- as.data.table(d1)

d2 <- d1[!is.na(bdt_mean) & !is.na(bdc_mean)]

CVt <- mean(d2$bdt_sd / d2$bdt_mean, na.rm = TRUE)
d2[is.na(bdt_sd), bdt_sd := bdt_mean * 1.25 * CVt]

CVc <- mean(d2$bdc_sd / d2$bdc_mean, na.rm = TRUE)
d2[is.na(bdc_sd), bdc_sd := bdc_mean * 1.25 * CVc]

d02 <- escalc(
  measure = "ROM",
  m1i = bdt_mean, sd1i = bdt_sd, n1i = replication,
  m2i = bdc_mean, sd2i = bdc_sd, n2i = replication,
  data = d2
)
d02 <- as.data.table(d02)

fit_all <- rma(yi, vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5, 5, 4, 2))

y_min <- 0
y_max <- max(sqrt(d02$vi), na.rm = TRUE)
y_pad <- 0.05 * (y_max - y_min)
y_lim <- c(y_min, y_max + y_pad)

x_lim <- c(-1.5, 2)

x_at <- seq(x_lim[1], x_lim[2], length.out = 5)
y_at <- seq(y_lim[1], y_lim[2], length.out = 5)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = "Funnel Plot-BD",
  cex.main = 2.4, font.main = 2,
  cex.lab = 2.1, font.lab = 1,
  col = "black", pch = 16,
  shade = FALSE, legend = FALSE,
  xlim = x_lim, ylim = y_lim,
  xaxt = "n", yaxt = "n"
)

axis(1, at = x_at, labels = round(x_at, 2), cex.axis = 1.8, font = 1, family = "Times New Roman")
axis(2, at = y_at, labels = round(y_at, 2), cex.axis = 1.8, font = 1, family = "Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2] - usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4] - usr[3])

line_height <- 0.07 * (usr[4] - usr[3])

text(
  x = x_left,
  y = y_bottom + 2 * line_height,
  labels = paste("Egger's test: p =", signif(egger_res$pval, 4)),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + line_height,
  labels = "Rosenberg's fail-safe number:",
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom,
  labels = paste0(
    "N=", fsn_res$fsn,
    "   P < ", ifelse(fsn_res$pval < 0.0001, "0.0001", signif(fsn_res$pval, 4))
  ),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

box(lwd = 1.5, col = "black")

dev.off()

canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/BD.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("Saved to:", output_path, "\n")



# ================= pH publication bias analysis (optimized version, compact funnel angle) =================
library(data.table)
library(readxl)
library(metafor)
library(magick)

# 1) load data
d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)

# 2) keep valid data
d2 <- d1[!is.na(pht_mean) & !is.na(phc_mean)]

# 3) impute SD using CV
CVt <- mean(d2$pht_sd / d2$pht_mean, na.rm = TRUE)
d2[is.na(pht_sd), pht_sd := pht_mean * 1.25 * CVt]

CVc <- mean(d2$phc_sd / d2$phc_mean, na.rm = TRUE)
d2[is.na(phc_sd), phc_sd := phc_mean * 1.25 * CVc]

# 4) effect size (ROM)
d02 <- escalc(
  measure = "ROM",
  m1i = pht_mean, sd1i = pht_sd, n1i = replication,
  m2i = phc_mean, sd2i = phc_sd, n2i = replication,
  data = d2
)
d02 <- as.data.table(d02)

# 5) random-effects model
fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

# 6) Egger test & fail-safe N
egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

# ================= plot =================
temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5, 5, 4, 2))

# axis limits (reduced horizontal margin, tighter funnel angle)
x_max <- max(abs(d02$yi), na.rm = TRUE)
x_lim <- c(-1.02 * x_max, 1.02 * x_max)

y_max <- max(sqrt(d02$vi), na.rm = TRUE)
y_lim <- c(0, y_max * 1.5)

# 5 x-ticks
x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

# funnel plot
funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = "Funnel Plot - pH",
  xlim = x_lim,
  ylim = y_lim,
  cex.main = 2.4,
  font.main = 2,
  cex.lab = 2.2,
  font.lab = 1,
  col = "black",
  pch = 16,
  shade = FALSE,
  legend = FALSE,
  xaxt = "n",
  yaxt = "n",
  level = 0.95
)

# custom axes
axis(1, at = x_custom, labels = x_custom, cex.axis = 1.8, family = "Times New Roman")
axis(2, at = y_at, labels = round(y_at, 2), cex.axis = 1.8, family = "Times New Roman")

# text position
usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2] - usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4] - usr[3])
line_height <- 0.07 * (usr[4] - usr[3])

# text annotations (3 lines)
text(
  x = x_left,
  y = y_bottom,
  labels = paste0(
    "N = ", fsn_res$fsn,
    "   P < ",
    ifelse(fsn_res$pval < 0.0001, "0.0001", signif(fsn_res$pval, 4))
  ),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + line_height,
  labels = "Rosenberg's fail-safe number:",
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + 2 * line_height,
  labels = paste("Egger's test: p =", signif(egger_res$pval, 4)),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

# border
box(lwd = 1.5, col = "black")

dev.off()

# save
canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏倚图/pH.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("Saved to:", output_path, "\n")





# ================= SOC publication bias analysis (optimized, compact funnel angle) =================
library(data.table)
library(readxl)
library(metafor)
library(magick)

# 1) load data
d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(soct_mean) & !is.na(socc_mean)]

# 2) impute SD using CV
CVt <- mean(d2$soct_sd / d2$soct_mean, na.rm = TRUE)
d2[is.na(soct_sd), soct_sd := soct_mean * 1.25 * CVt]

CVc <- mean(d2$socc_sd / socc_mean, na.rm = TRUE)
d2[is.na(socc_sd), socc_sd := socc_mean * 1.25 * CVc]

# 3) effect size
d02 <- escalc(
  measure = "ROM",
  m1i = soct_mean, sd1i = soct_sd, n1i = replication,
  m2i = socc_mean, sd2i = socc_sd, n2i = replication,
  data = d2
)
d02 <- as.data.table(d02)

# 4) random-effects model
fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

# 5) Egger test & fail-safe N
egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

# ================= plot =================
temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5, 5, 4, 2))

# axis limits (tight funnel angle)
x_max <- max(abs(d02$yi), na.rm = TRUE)
x_lim <- c(-1.02 * x_max, 1.02 * x_max)

y_max <- max(sqrt(d02$vi), na.rm = TRUE)
y_lim <- c(0, y_max * 1.5)

# 5 x ticks
x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

# funnel plot
funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = "Funnel Plot - SOC",
  xlim = x_lim,
  ylim = y_lim,
  cex.main = 2.4,
  font.main = 2,
  cex.lab = 2.2,
  font.lab = 1,
  col = "black",
  pch = 16,
  shade = FALSE,
  legend = FALSE,
  xaxt = "n",
  yaxt = "n",
  level = 0.95
)

# axes
axis(1, at = x_custom, labels = x_custom, cex.axis = 1.8, family = "Times New Roman")
axis(2, at = y_at, labels = round(y_at, 2), cex.axis = 1.8, family = "Times New Roman")

# text position
usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2] - usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4] - usr[3])
line_height <- 0.07 * (usr[4] - usr[3])

# annotations
text(
  x = x_left,
  y = y_bottom,
  labels = paste0(
    "N = ", fsn_res$fsn,
    "   P < ",
    ifelse(fsn_res$pval < 0.0001, "0.0001", signif(fsn_res$pval, 4))
  ),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + line_height,
  labels = "Rosenberg's fail-safe number:",
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + 2 * line_height,
  labels = paste("Egger's test: p =", signif(egger_res$pval, 4)),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

# border
box(lwd = 1.5, col = "black")

dev.off()

# save
canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏倚图/soc.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("Saved to:", output_path, "\n")


# ================= C/N publication bias analysis (optimized, compact funnel angle) =================
library(data.table)
library(readxl)
library(metafor)
library(magick)

# 1) load data
d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(cnt_mean) & !is.na(cnc_mean)]

# 2) impute SD using CV
CVt <- mean(d2$cnt_sd / d2$cnt_mean, na.rm = TRUE)
d2[is.na(cnt_sd), cnt_sd := cnt_mean * 1.25 * CVt]

CVc <- mean(d2$cnc_sd / cnc_mean, na.rm = TRUE)
d2[is.na(cnc_sd), cnc_sd := cnc_mean * 1.25 * CVc]

# 3) effect size
d02 <- escalc(
  measure = "ROM",
  m1i = cnt_mean, sd1i = cnt_sd, n1i = replication,
  m2i = cnc_mean, sd2i = cnc_sd, n2i = replication,
  data = d2
)
d02 <- as.data.table(d02)

# 4) random-effects model
fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

# 5) Egger test & fail-safe N
egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

# ================= plot =================
temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5, 5, 4, 2))

# axis limits (tight funnel)
x_max <- max(abs(d02$yi), na.rm = TRUE)
x_lim <- c(-1.02 * x_max, 1.02 * x_max)

y_max <- max(sqrt(d02$vi), na.rm = TRUE)
y_lim <- c(0, y_max * 1.5)

# 5 x-ticks
x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

# funnel plot
funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = "Funnel Plot - C/N",
  xlim = x_lim,
  ylim = y_lim,
  cex.main = 2.4,
  font.main = 2,
  cex.lab = 2.2,
  font.lab = 1,
  col = "black",
  pch = 16,
  shade = FALSE,
  legend = FALSE,
  xaxt = "n",
  yaxt = "n",
  level = 0.95
)

# axes
axis(1, at = x_custom, labels = x_custom, cex.axis = 1.8, family = "Times New Roman")
axis(2, at = y_at, labels = round(y_at, 2), cex.axis = 1.8, family = "Times New Roman")

# text position
usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2] - usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4] - usr[3])
line_height <- 0.07 * (usr[4] - usr[3])

# annotations
text(
  x = x_left,
  y = y_bottom,
  labels = paste0(
    "N = ", fsn_res$fsn,
    "   P < ",
    ifelse(fsn_res$pval < 0.0001, "0.0001", signif(fsn_res$pval, 4))
  ),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + line_height,
  labels = "Rosenberg's fail-safe number:",
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + 2 * line_height,
  labels = paste("Egger's test: p =", signif(egger_res$pval, 4)),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

# border
box(lwd = 1.5, col = "black")

dev.off()

# save
canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏倚图/CN.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("Saved to:", output_path, "\n")





# ================= TN publication bias analysis (optimized, compact funnel angle) =================
library(data.table)
library(readxl)
library(metafor)
library(magick)

# 1) load data
d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(tnt_mean) & !is.na(tnc_mean)]

# 2) impute SD using CV
CVt <- mean(d2$tnt_sd / d2$tnt_mean, na.rm = TRUE)
d2[is.na(tnt_sd), tnt_sd := tnt_mean * 1.25 * CVt]

CVc <- mean(d2$tnc_sd / tnc_mean, na.rm = TRUE)
d2[is.na(tnc_sd), tnc_sd := tnc_mean * 1.25 * CVc]

# 3) effect size
d02 <- escalc(
  measure = "ROM",
  m1i = tnt_mean, sd1i = tnt_sd, n1i = replication,
  m2i = tnc_mean, sd2i = tnc_sd, n2i = replication,
  data = d2
)
d02 <- as.data.table(d02)

# 4) random-effects model
fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

# 5) Egger test & fail-safe N
egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

# ================= plot =================
temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5, 5, 4, 2))

# axis limits (tight funnel)
x_max <- max(abs(d02$yi), na.rm = TRUE)
x_lim <- c(-1.02 * x_max, 1.02 * x_max)

y_max <- max(sqrt(d02$vi), na.rm = TRUE)
y_lim <- c(0, y_max * 1.5)

# 5 x ticks
x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

# funnel plot
funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = "Funnel Plot - TN",
  xlim = x_lim,
  ylim = y_lim,
  cex.main = 2.4,
  font.main = 2,
  cex.lab = 2.2,
  font.lab = 1,
  col = "black",
  pch = 16,
  shade = FALSE,
  legend = FALSE,
  xaxt = "n",
  yaxt = "n",
  level = 0.95
)

# axes
axis(1, at = x_custom, labels = x_custom, cex.axis = 1.8, family = "Times New Roman")
axis(2, at = y_at, labels = round(y_at, 2), cex.axis = 1.8, family = "Times New Roman")

# text position
usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2] - usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4] - usr[3])
line_height <- 0.07 * (usr[4] - usr[3])

# annotations
text(
  x = x_left,
  y = y_bottom,
  labels = paste0(
    "N = ", fsn_res$fsn,
    "   P < ",
    ifelse(fsn_res$pval < 0.0001, "0.0001", signif(fsn_res$pval, 4))
  ),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + line_height,
  labels = "Rosenberg's fail-safe number:",
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + 2 * line_height,
  labels = paste("Egger's test: p =", signif(egger_res$pval, 4)),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

# border
box(lwd = 1.5, col = "black")

dev.off()

# save
canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏倚图/TN.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("Saved to:", output_path, "\n")






library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(nh4t_mean) & !is.na(nh4c_mean)]

CVt <- mean(d2$nh4t_sd / d2$nh4t_mean, na.rm=TRUE)
d2[is.na(nh4t_sd), nh4t_sd := nh4t_mean * 1.25 * CVt]

CVc <- mean(d2$nh4c_sd / d2$nh4c_mean, na.rm=TRUE)
d2[is.na(nh4c_sd), nh4c_sd := nh4c_mean * 1.25 * CVc]

d02 <- escalc(
  measure="ROM",
  m1i=nh4t_mean, sd1i=nh4t_sd, n1i=replication,
  m2i=nh4c_mean, sd2i=nh4c_sd, n2i=replication,
  data=d2
)
d02 <- as.data.table(d02)

fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5,5,4,2))

x_max <- max(abs(d02$yi), na.rm=TRUE)
x_lim <- c(-1.02*x_max, 1.02*x_max)

y_max <- max(sqrt(d02$vi), na.rm=TRUE)
y_lim <- c(0, y_max*1.5)

x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out=6)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = expression(bold("Funnel Plot - NH"[4]^"+" * "-N")),
  xlim = x_lim, ylim = y_lim,
  cex.main = 2.4, font.main = 2,
  cex.lab = 2.2, font.lab = 1,
  col = "black", pch = 16,
  shade = FALSE, legend = FALSE,
  xaxt = "n", yaxt = "n",
  level = 0.95
)

axis(1, at = x_custom, labels = x_custom, cex.axis=1.8, family="Times New Roman")
axis(2, at = y_at, labels = round(y_at,2), cex.axis=1.8, family="Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2]-usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4]-usr[3])
line_height <- 0.07 * (usr[4]-usr[3])

text(x = x_left, y = y_bottom,
     labels = paste0("N = ", fsn_res$fsn, "   P < ",
                     ifelse(fsn_res$pval<0.0001,"0.0001", signif(fsn_res$pval,4))),
     cex = 1.5, adj=0, font=2, family="Times New Roman")

text(x = x_left, y = y_bottom + line_height,
     labels = "Rosenberg's fail-safe number:",
     cex = 1.5, adj=0, font=2, family="Times New Roman")

text(x = x_left, y = y_bottom + 2*line_height,
     labels = paste("Egger's test: p =", signif(egger_res$pval,4)),
     cex = 1.5, adj=0, font=2, family="Times New Roman")

box(lwd = 1.5, col = "black")
dev.off()

canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/NH4-N.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("PNG 已保存至：", output_path, "\n")




library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(no3t_mean) & !is.na(no3c_mean)]

CVt <- mean(d2$no3t_sd / d2$no3t_mean, na.rm=TRUE)
d2[is.na(no3t_sd), no3t_sd := no3t_mean * 1.25 * CVt]

CVc <- mean(d2$no3c_sd / d2$no3c_mean, na.rm=TRUE)
d2[is.na(no3c_sd), no3c_sd := no3c_mean * 1.25 * CVc]

d02 <- escalc(
  measure="ROM",
  m1i=no3t_mean, sd1i=no3t_sd, n1i=replication,
  m2i=no3c_mean, sd2i=no3c_sd, n2i=replication,
  data=d2
)

d02 <- as.data.table(d02)

fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5,5,4,2))

x_max <- max(abs(d02$yi), na.rm=TRUE)
x_lim <- c(-1.02*x_max, 1.02*x_max)

y_max <- max(sqrt(d02$vi), na.rm=TRUE)
y_lim <- c(0, y_max*1.5)

x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out=6)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = expression(bold("Funnel Plot - NO"[3]^"-" * "-N")),
  xlim = x_lim, ylim = y_lim,
  cex.main = 2.4, font.main = 2,
  cex.lab = 2.2, font.lab = 1,
  col = "black", pch = 16,
  shade = FALSE, legend = FALSE,
  xaxt = "n", yaxt = "n",
  level = 0.95
)

axis(1, at = x_custom, labels = x_custom, cex.axis=1.8, family="Times New Roman")
axis(2, at = y_at, labels = round(y_at,2), cex.axis=1.8, family="Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2]-usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4]-usr[3])
line_height <- 0.07 * (usr[4]-usr[3])

text(x = x_left, y = y_bottom,
     labels = paste0("N = ", fsn_res$fsn, "   P < ",
                     ifelse(fsn_res$pval<0.0001,"0.0001", signif(fsn_res$pval,4))),
     cex = 1.5, adj=0, font=2, family="Times New Roman")

text(x = x_left, y = y_bottom + line_height,
     labels = "Rosenberg's fail-safe number:",
     cex = 1.5, adj=0, font=2, family="Times New Roman")

text(x = x_left, y = y_bottom + 2*line_height,
     labels = paste("Egger's test: p =", signif(egger_res$pval,4)),
     cex = 1.5, adj=0, font=2, family="Times New Roman")

box(lwd = 1.5, col = "black")
dev.off()

canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/NO3-N.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("PNG 已保存至：", output_path, "\n")















library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(apt_mean) & !is.na(apc_mean)]

CVt <- mean(d2$apt_sd / d2$apt_mean, na.rm=TRUE)
d2[is.na(apt_sd), apt_sd := apt_mean * 1.25 * CVt]

CVc <- mean(d2$apc_sd / d2$apc_mean, na.rm=TRUE)
d2[is.na(apc_sd), apc_sd := apc_mean * 1.25 * CVc]

d02 <- escalc(
  measure="ROM",
  m1i=apt_mean, sd1i=apt_sd, n1i=replication,
  m2i=apc_mean, sd2i=apc_sd, n2i=replication,
  data=d2
)

d02 <- as.data.table(d02)

fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5,5,4,2))

x_max <- max(abs(d02$yi), na.rm=TRUE)
x_lim <- c(-1.02*x_max, 1.02*x_max)

y_max <- max(sqrt(d02$vi), na.rm=TRUE)
y_lim <- c(0, y_max*1.5)

x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = expression(bold("Funnel Plot - AP")),
  xlim = x_lim, ylim = y_lim,
  cex.main = 2.4, font.main = 2,
  cex.lab = 2.2, font.lab = 1,
  col = "black", pch = 16,
  shade = FALSE, legend = FALSE,
  xaxt = "n", yaxt = "n",
  level = 0.95
)

axis(1, at = x_custom, labels = x_custom, cex.axis=1.8, family="Times New Roman")
axis(2, at = y_at, labels = round(y_at,2), cex.axis=1.8, family="Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2]-usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4]-usr[3])
line_height <- 0.07 * (usr[4]-usr[3])

text(x = x_left, y = y_bottom,
     labels = paste0("N = ", fsn_res$fsn, "   P < ",
                     ifelse(fsn_res$pval<0.0001,"0.0001", signif(fsn_res$pval,4))),
     cex = 1.5, adj=0, font=2, family="Times New Roman")

text(x = x_left, y = y_bottom + line_height,
     labels = "Rosenberg's fail-safe number:",
     cex = 1.5, adj=0, font=2, family="Times New Roman")

text(x = x_left, y = y_bottom + 2*line_height,
     labels = paste("Egger's test: p =", signif(egger_res$pval,4)),
     cex = 1.5, adj=0, font=2, family="Times New Roman")

box(lwd = 1.5, col = "black")
dev.off()

canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/AP.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("PNG 已保存至：", output_path, "\n")



library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(akt_mean) & !is.na(akc_mean)]

CVt <- mean(d2$akt_sd / d2$akt_mean, na.rm=TRUE)
d2[is.na(akt_sd), akt_sd := akt_mean * 1.25 * CVt]

CVc <- mean(d2$akc_sd / d2$akc_mean, na.rm=TRUE)
d2[is.na(akc_sd), akc_sd := akc_mean * 1.25 * CVc]

d02 <- escalc(
  measure="ROM",
  m1i=akt_mean, sd1i=akt_sd, n1i=replication,
  m2i=akc_mean, sd2i=akc_sd, n2i=replication,
  data=d2
)

d02 <- as.data.table(d02)

fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5,5,4,2))

x_max <- max(abs(d02$yi), na.rm=TRUE)
x_lim <- c(-1.02*x_max, 1.02*x_max)

y_max <- max(sqrt(d02$vi), na.rm=TRUE)
y_lim <- c(0, y_max*1.5)

x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = expression(bold("Funnel Plot - AK")),
  xlim = x_lim, ylim = y_lim,
  cex.main = 2.4, font.main = 2,
  cex.lab = 2.2, font.lab = 1,
  col = "black", pch = 16,
  shade = FALSE, legend = FALSE,
  xaxt = "n", yaxt = "n",
  level = 0.95
)

axis(1, at = x_custom, labels = x_custom, cex.axis=1.8, family="Times New Roman")
axis(2, at = y_at, labels = round(y_at,2), cex.axis=1.8, family="Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2]-usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4]-usr[3])
line_height <- 0.07 * (usr[4]-usr[3])

text(x = x_left, y = y_bottom,
     labels = paste0("N = ", fsn_res$fsn, "   P < ",
                     ifelse(fsn_res$pval<0.0001,"0.0001", signif(fsn_res$pval,4))),
     cex = 1.5, adj=0, font=2, family="Times New Roman")

text(x = x_left, y = y_bottom + line_height,
     labels = "Rosenberg's fail-safe number:",
     cex = 1.5, adj=0, font=2, family="Times New Roman")

text(x = x_left, y = y_bottom + 2*line_height,
     labels = paste("Egger's test: p =", signif(egger_res$pval,4)),
     cex = 1.5, adj=0, font=2, family="Times New Roman")

box(lwd = 1.5, col = "black")
dev.off()

canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/AK.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("PNG 已保存至：", output_path, "\n")



library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(mbct_mean) & !is.na(mbcc_mean)]

CVt <- mean(d2$mbct_sd / d2$mbct_mean, na.rm=TRUE)
d2[is.na(mbct_sd), mbct_sd := mbct_mean * 1.25 * CVt]

CVc <- mean(d2$mbcc_sd / d2$mbcc_mean, na.rm=TRUE)
d2[is.na(mbcc_sd), mbcc_sd := mbcc_mean * 1.25 * CVc]

d02 <- escalc(
  measure="ROM",
  m1i=mbct_mean, sd1i=mbct_sd, n1i=replication,
  m2i=mbcc_mean, sd2i=mbcc_sd, n2i=replication,
  data=d2
)
d02 <- as.data.table(d02)

fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5,5,4,2))

x_max <- max(abs(d02$yi), na.rm=TRUE)
x_lim <- c(-1.02*x_max, 1.02*x_max)

y_max <- max(sqrt(d02$vi), na.rm=TRUE)
y_lim <- c(0, y_max*1.5)

x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = expression(bold("Funnel Plot - MBC")),
  xlim = x_lim,
  ylim = y_lim,
  cex.main = 2.4,
  font.main = 2,
  cex.lab = 2.2,
  font.lab = 1,
  col = "black",
  pch = 16,
  shade = FALSE,
  legend = FALSE,
  xaxt = "n",
  yaxt = "n",
  level = 0.95
)

axis(1, at = x_custom, labels = x_custom, cex.axis=1.8, family="Times New Roman")
axis(2, at = y_at, labels = round(y_at,2), cex.axis=1.8, family="Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2]-usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4]-usr[3])
line_height <- 0.07 * (usr[4]-usr[3])

text(
  x = x_left,
  y = y_bottom,
  labels = paste0("N = ", fsn_res$fsn, "   P < ",
                  ifelse(fsn_res$pval<0.0001,"0.0001", signif(fsn_res$pval,4))),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + line_height,
  labels = "Rosenberg's fail-safe number:",
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + 2*line_height,
  labels = paste("Egger's test: p =", signif(egger_res$pval,4)),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

box(lwd = 1.5, col = "black")
dev.off()

canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/MBC.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("PNG 已保存至：", output_path, "\n")




library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(mbnt_mean) & !is.na(mbnc_mean)]

CVt <- mean(d2$mbnt_sd / d2$mbnt_mean, na.rm=TRUE)
d2[is.na(mbnt_sd), mbnt_sd := mbnt_mean * 1.25 * CVt]

CVc <- mean(d2$mbnc_sd / d2$mbnc_mean, na.rm=TRUE)
d2[is.na(mbnc_sd), mbnc_sd := mbnc_mean * 1.25 * CVc]

d02 <- escalc(
  measure="ROM",
  m1i=mbnt_mean, sd1i=mbnt_sd, n1i=replication,
  m2i=mbnc_mean, sd2i=mbnc_sd, n2i=replication,
  data=d2
)
d02 <- as.data.table(d02)

fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5,5,4,2))

x_max <- max(abs(d02$yi), na.rm=TRUE)
x_lim <- c(-1.05*x_max, 1.05*x_max)

y_max <- max(sqrt(d02$vi), na.rm=TRUE)
y_lim <- c(0, y_max*1.5)

x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = expression(bold("Funnel Plot - MBN")),
  xlim = x_lim,
  ylim = y_lim,
  cex.main = 2.4,
  font.main = 2,
  cex.lab = 2.2,
  font.lab = 1,
  col = "black",
  pch = 16,
  shade = FALSE,
  legend = FALSE,
  xaxt = "n",
  yaxt = "n",
  level = 0.95
)

axis(1, at = x_custom, labels = x_custom, cex.axis=1.8, family="Times New Roman")
axis(2, at = y_at, labels = round(y_at,2), cex.axis=1.8, family="Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2]-usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4]-usr[3])
line_height <- 0.07 * (usr[4]-usr[3])

text(
  x = x_left,
  y = y_bottom,
  labels = paste0("N = ", fsn_res$fsn, "   P < ",
                  ifelse(fsn_res$pval<0.0001,"0.0001", signif(fsn_res$pval,4))),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + line_height,
  labels = "Rosenberg's fail-safe number:",
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + 2*line_height,
  labels = paste("Egger's test: p =", signif(egger_res$pval,4)),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

box(lwd = 1.5, col = "black")
dev.off()

canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/MBN.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("PNG 已保存至：", output_path, "\n")





library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(ureat_mean) & !is.na(ureac_mean)]

CVt <- mean(d2$ureat_sd / d2$ureat_mean, na.rm=TRUE)
d2[is.na(ureat_sd), ureat_sd := ureat_mean * 1.25 * CVt]

CVc <- mean(d2$ureac_sd / d2$ureac_mean, na.rm=TRUE)
d2[is.na(ureac_sd), ureac_sd := ureac_mean * 1.25 * CVc]

d02 <- escalc(
  measure="ROM",
  m1i=ureat_mean, sd1i=ureat_sd, n1i=replication,
  m2i=ureac_mean, sd2i=ureac_sd, n2i=replication,
  data=d2
)
d02 <- as.data.table(d02)

fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5,5,4,2))

x_max <- max(abs(d02$yi), na.rm=TRUE)
x_lim <- c(-1.05*x_max, 1.05*x_max)

y_max <- max(sqrt(d02$vi), na.rm=TRUE)
y_lim <- c(0, y_max*1.5)

x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = expression(bold("Funnel Plot - Urea")),
  xlim = x_lim,
  ylim = y_lim,
  cex.main = 2.4,
  font.main = 2,
  cex.lab = 2.2,
  font.lab = 1,
  col = "black",
  pch = 16,
  shade = FALSE,
  legend = FALSE,
  xaxt = "n",
  yaxt = "n",
  level = 0.95
)

axis(1, at = x_custom, labels = x_custom, cex.axis=1.8, family="Times New Roman")
axis(2, at = y_at, labels = round(y_at,2), cex.axis=1.8, family="Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2]-usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4]-usr[3])
line_height <- 0.07 * (usr[4]-usr[3])

text(
  x = x_left,
  y = y_bottom,
  labels = paste0("N = ", fsn_res$fsn, "   P < ",
                  ifelse(fsn_res$pval<0.0001,"0.0001", signif(fsn_res$pval,4))),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + line_height,
  labels = "Rosenberg's fail-safe number:",
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

text(
  x = x_left,
  y = y_bottom + 2*line_height,
  labels = paste("Egger's test: p =", signif(egger_res$pval,4)),
  cex = 1.5,
  adj = 0,
  font = 2,
  family = "Times New Roman"
)

box(lwd = 1.5, col = "black")
dev.off()

canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/Urea.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("PNG 已保存至：", output_path, "\n")





library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(dht_mean) & !is.na(dhc_mean)]

CVt <- mean(d2$dht_sd / d2$dht_mean, na.rm=TRUE)
d2[is.na(dht_sd), dht_sd := dht_mean * 1.25 * CVt]
CVc <- mean(d2$dhc_sd / d2$dhc_mean, na.rm=TRUE)
d2[is.na(dhc_sd), dhc_sd := dhc_mean * 1.25 * CVc]

d02 <- escalc(
  measure="ROM",
  m1i=dht_mean, sd1i=dht_sd, n1i=replication,
  m2i=dhc_mean, sd2i=dhc_sd, n2i=replication,
  data=d2
)

d02 <- as.data.table(d02)

fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5,5,4,2))

x_max <- max(abs(d02$yi), na.rm=TRUE)
x_lim <- c(-1.05*x_max, 1.05*x_max)

y_max <- max(sqrt(d02$vi), na.rm=TRUE)
y_lim <- c(0, y_max*1.5)

x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = expression(bold("Funnel Plot - Dehydrogenase")),
  xlim = x_lim, ylim = y_lim,
  cex.main = 2.4, font.main = 2,
  cex.lab = 2.2, font.lab = 1,
  col = "black", pch = 16,
  shade = FALSE, legend = FALSE,
  xaxt = "n", yaxt = "n",
  level = 0.95
)

axis(1, at = x_custom, labels = x_custom, cex.axis=1.8, family="Times New Roman")
axis(2, at = y_at, labels = round(y_at,2), cex.axis=1.8, family="Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2]-usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4]-usr[3])
line_height <- 0.07 * (usr[4]-usr[3])

text(
  x = x_left, y = y_bottom,
  labels = paste0("N = ", fsn_res$fsn, "   P < ",
                  ifelse(fsn_res$pval<0.0001,"0.0001", signif(fsn_res$pval,4))),
  cex = 1.5, adj=0, font=2, family="Times New Roman"
)

text(
  x = x_left, y = y_bottom + line_height,
  labels = "Rosenberg's fail-safe number:",
  cex = 1.5, adj=0, font=2, family="Times New Roman"
)

text(
  x = x_left, y = y_bottom + 2*line_height,
  labels = paste("Egger's test: p =", signif(egger_res$pval,4)),
  cex = 1.5, adj=0, font=2, family="Times New Roman"
)

box(lwd = 1.5, col = "black")
dev.off()

canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/Dehydrogenase.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("PNG saved to:", output_path, "\n")





library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(phoht_mean) & !is.na(phohc_mean)]

CVt <- mean(d2$phoht_sd / d2$phoht_mean, na.rm=TRUE)
d2[is.na(phoht_sd), phoht_sd := phoht_mean * 1.25 * CVt]

CVc <- mean(d2$phohc_sd / d2$phohc_mean, na.rm=TRUE)
d2[is.na(phohc_sd), phohc_sd := phohc_mean * 1.25 * CVc]

d02 <- escalc(
  measure="ROM",
  m1i=phoht_mean, sd1i=phoht_sd, n1i=replication,
  m2i=phohc_mean, sd2i=phohc_sd, n2i=replication,
  data=d2
)

d02 <- as.data.table(d02)

fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5,5,4,2))

x_max <- max(abs(d02$yi), na.rm=TRUE)
x_lim <- c(-1.05*x_max, 1.05*x_max)

y_max <- max(sqrt(d02$vi), na.rm=TRUE)
y_lim <- c(0, y_max*1.5)

x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = expression(bold("Funnel Plot - Acid phosphatase")),
  xlim = x_lim, ylim = y_lim,
  cex.main = 2.4, font.main = 2,
  cex.lab = 2.2, font.lab = 1,
  col = "black", pch = 16,
  shade = FALSE, legend = FALSE,
  xaxt = "n", yaxt = "n",
  level = 0.95
)

axis(1, at = x_custom, labels = x_custom, cex.axis=1.8, family="Times New Roman")
axis(2, at = y_at, labels = round(y_at,2), cex.axis=1.8, family="Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2]-usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4]-usr[3])
line_height <- 0.07 * (usr[4]-usr[3])

text(
  x = x_left, y = y_bottom,
  labels = paste0(
    "N = ", fsn_res$fsn,
    "   P < ",
    ifelse(fsn_res$pval < 0.0001, "0.0001", signif(fsn_res$pval, 4))
  ),
  cex = 1.5, adj = 0, font = 2, family = "Times New Roman"
)

text(
  x = x_left, y = y_bottom + line_height,
  labels = "Rosenberg's fail-safe number:",
  cex = 1.5, adj = 0, font = 2, family = "Times New Roman"
)

text(
  x = x_left, y = y_bottom + 2 * line_height,
  labels = paste("Egger's test: p =", signif(egger_res$pval, 4)),
  cex = 1.5, adj = 0, font = 2, family = "Times New Roman"
)

box(lwd = 1.5, col = "black")
dev.off()

canvas <- image_read(temp_img)

output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/Acid_phosphatase.png"
image_write(canvas, path = output_path, format = "png")

file.remove(temp_img)

cat("PNG saved to:", output_path, "\n")




library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(phooht_mean) & !is.na(phoohc_mean)]

CVt <- mean(d2$phooht_sd / d2$phooht_mean, na.rm=TRUE)
d2[is.na(phooht_sd), phooht_sd := phooht_mean * 1.25 * CVt]

CVc <- mean(d2$phoohc_sd / d2$phoohc_mean, na.rm=TRUE)
d2[is.na(phoohc_sd), phoohc_sd := phoohc_mean * 1.25 * CVc]

d02 <- escalc(
  measure="ROM",
  m1i=phooht_mean, sd1i=phooht_sd, n1i=replication,
  m2i=phoohc_mean, sd2i=phoohc_sd, n2i=replication,
  data=d2
)

d02 <- as.data.table(d02)

fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5,5,4,2))

x_max <- max(abs(d02$yi), na.rm=TRUE)
x_lim <- c(-1.05*x_max, 1.05*x_max)

y_max <- max(sqrt(d02$vi), na.rm=TRUE)
y_lim <- c(0, y_max*1.5)

x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = "",
  xlim = x_lim, ylim = y_lim,
  cex.lab = 2.2, font.lab = 1,
  col = "black", pch = 16,
  shade = FALSE, legend = FALSE,
  xaxt = "n", yaxt = "n",
  level = 0.95
)

axis(1, at = x_custom, labels = x_custom, cex.axis=1.8, family="Times New Roman")
axis(2, at = y_at, labels = round(y_at,2), cex.axis=1.8, family="Times New Roman")

usr <- par("usr")
x_center <- (usr[1] + usr[2]) / 2
x_shift <- -0.05 * (usr[2] - usr[1])

mtext(
  "Funnel Plot - Alkaline phosphatase",
  side = 3, line = 2,
  at = x_center + x_shift,
  adj = 0.5,
  cex = 2.4, font = 2,
  family = "Times New Roman"
)

x_left <- usr[1] + 0.02 * (usr[2]-usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4]-usr[3])
line_height <- 0.07 * (usr[4]-usr[3])

text(
  x = x_left, y = y_bottom,
  labels = paste0(
    "N = ", fsn_res$fsn,
    "   P < ",
    ifelse(fsn_res$pval < 0.0001, "0.0001", signif(fsn_res$pval, 4))
  ),
  cex = 1.5, adj = 0, font = 2, family = "Times New Roman"
)

text(
  x = x_left, y = y_bottom + line_height,
  labels = "Rosenberg's fail-safe number:",
  cex = 1.5, adj = 0, font = 2, family = "Times New Roman"
)

text(
  x = x_left, y = y_bottom + 2 * line_height,
  labels = paste("Egger's test: p =", signif(egger_res$pval, 4)),
  cex = 1.5, adj = 0, font = 2, family = "Times New Roman"
)

box(lwd = 1.5, col = "black")
dev.off()

canvas <- image_read(temp_img)

output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/Alkaline_phosphatase.png"
image_write(canvas, path = output_path, format = "png")

file.remove(temp_img)

cat("PNG saved to:", output_path, "\n")



library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(catt_mean) & !is.na(catc_mean)]

CVt <- mean(d2$catt_sd / d2$catt_mean, na.rm=TRUE)
d2[is.na(catt_sd), catt_sd := catt_mean * 1.25 * CVt]

CVc <- mean(d2$catc_sd / catc_mean, na.rm=TRUE)
d2[is.na(catc_sd), catc_sd := catc_mean * 1.25 * CVc]

d02 <- escalc(
  measure="ROM",
  m1i=catt_mean, sd1i=catt_sd, n1i=replication,
  m2i=catc_mean, sd2i=catc_sd, n2i=replication,
  data=d2
)

d02 <- as.data.table(d02)

fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5,5,4,2))

x_max <- max(abs(d02$yi), na.rm=TRUE)
x_lim <- c(-1.05 * x_max, 1.05 * x_max)

y_max <- max(sqrt(d02$vi), na.rm=TRUE)
y_lim <- c(0, y_max * 1.5)

x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = expression(bold("Funnel Plot - Catalase")),
  xlim = x_lim, ylim = y_lim,
  cex.main = 2.4, font.main = 2,
  cex.lab = 2.2, font.lab = 1,
  col = "black", pch = 16,
  shade = FALSE, legend = FALSE,
  xaxt = "n", yaxt = "n",
  level = 0.95
)

axis(1, at = x_custom, labels = x_custom, cex.axis=1.8, family="Times New Roman")
axis(2, at = y_at, labels = round(y_at,2), cex.axis=1.8, family="Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2]-usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4]-usr[3])
line_height <- 0.07 * (usr[4]-usr[3])

text(
  x = x_left, y = y_bottom,
  labels = paste0(
    "N = ", fsn_res$fsn,
    "   P < ",
    ifelse(fsn_res$pval < 0.0001, "0.0001", signif(fsn_res$pval, 4))
  ),
  cex = 1.5, adj = 0, font = 2, family = "Times New Roman"
)

text(
  x = x_left, y = y_bottom + line_height,
  labels = "Rosenberg's fail-safe number:",
  cex = 1.5, adj = 0, font = 2, family = "Times New Roman"
)

text(
  x = x_left, y = y_bottom + 2 * line_height,
  labels = paste("Egger's test: p =", signif(egger_res$pval, 4)),
  cex = 1.5, adj = 0, font = 2, family = "Times New Roman"
)

box(lwd = 1.5, col = "black")
dev.off()

canvas <- image_read(temp_img)

output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/Catalase.png"
image_write(canvas, path = output_path, format = "png")

file.remove(temp_img)

cat("PNG saved to:", output_path, "\n")


library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(bgt_mean) & !is.na(bgc_mean)]

CVt <- mean(d2$bgt_sd / d2$bgt_mean, na.rm=TRUE)
d2[is.na(bgt_sd), bgt_sd := bgt_mean * 1.25 * CVt]

CVc <- mean(d2$bgc_sd / d2$bgc_mean, na.rm=TRUE)
d2[is.na(bgc_sd), bgc_sd := bgc_mean * 1.25 * CVc]

d02 <- escalc(
  measure="ROM",
  m1i=bgt_mean, sd1i=bgt_sd, n1i=replication,
  m2i=bgc_mean, sd2i=bgc_sd, n2i=replication,
  data=d2
)

d02 <- as.data.table(d02)

fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5,5,4,2))

x_max <- max(abs(d02$yi), na.rm=TRUE)
x_lim <- c(-1.05 * x_max, 1.05 * x_max)

y_max <- max(sqrt(d02$vi), na.rm=TRUE)
y_lim <- c(0, y_max * 1.5)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = expression(bold("Funnel Plot - β-glucosidase")),
  xlim = x_lim, ylim = y_lim,
  cex.main = 2.4, font.main = 2,
  cex.lab = 2.2, font.lab = 1,
  col = "black", pch = 16,
  shade = FALSE, legend = FALSE,
  xaxt = "n", yaxt = "n",
  level = 0.95
)

x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

axis(1, at = x_custom, labels = x_custom, cex.axis=1.8, family="Times New Roman")
axis(2, at = y_at, labels = round(y_at,2), cex.axis=1.8, family="Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2] - usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4] - usr[3])
line_height <- 0.07 * (usr[4] - usr[3])

text(
  x = x_left, y = y_bottom,
  labels = paste0(
    "N = ", fsn_res$fsn,
    "   P < ",
    ifelse(fsn_res$pval < 0.0001, "0.0001", signif(fsn_res$pval, 4))
  ),
  cex = 1.5, adj = 0, font = 2, family = "Times New Roman"
)

text(
  x = x_left, y = y_bottom + line_height,
  labels = "Rosenberg's fail-safe number:",
  cex = 1.5, adj = 0, font = 2, family = "Times New Roman"
)

text(
  x = x_left, y = y_bottom + 2 * line_height,
  labels = paste("Egger's test: p =", signif(egger_res$pval, 4)),
  cex = 1.5, adj = 0, font = 2, family = "Times New Roman"
)

box(lwd = 1.5, col = "black")
dev.off()

canvas <- image_read(temp_img)

output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/β-glucosidase.png"
image_write(canvas, path = output_path, format = "png")

file.remove(temp_img)

cat("PNG saved to:", output_path, "\n")




library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(shannonbt_mean) & !is.na(shannonbc_mean)]

CVt <- mean(d2$shannonbt_sd / d2$shannonbt_mean, na.rm=TRUE)
d2[is.na(shannonbt_sd), shannonbt_sd := shannonbt_mean * 1.25 * CVt]

CVc <- mean(d2$shannonbc_sd / d2$shannonbc_mean, na.rm=TRUE)
d2[is.na(shannonbc_sd), shannonbc_sd := shannonbc_mean * 1.25 * CVc]

d02 <- escalc(
  measure="ROM",
  m1i=shannonbt_mean, sd1i=shannonbt_sd, n1i=replication,
  m2i=shannonbc_mean, sd2i=shannonbc_sd, n2i=replication,
  data=d2
)

d02 <- as.data.table(d02)

fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5,5,4,2))

x_max <- max(abs(d02$yi), na.rm=TRUE)
x_lim <- c(-1.05*x_max, 1.05*x_max)
y_max <- max(sqrt(d02$vi), na.rm=TRUE)
y_lim <- c(0, y_max*1.5)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = expression(bold("Funnel Plot - Shannon Bacteria")),
  xlim = x_lim, ylim = y_lim,
  cex.main = 2.4, font.main = 2,
  cex.lab = 2.2, font.lab = 1,
  col = "black", pch = 16,
  shade = FALSE, legend = FALSE,
  level = 0.95
)

x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

axis(1, at = x_custom, labels = x_custom, cex.axis=1.8, family="Times New Roman")
axis(2, at = y_at, labels = round(y_at,2), cex.axis=1.8, family="Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2]-usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4]-usr[3])
line_height <- 0.07 * (usr[4]-usr[3])

text(x_left, y_bottom,
     paste0("N = ", fsn_res$fsn, "   P < ",
            ifelse(fsn_res$pval<0.0001,"0.0001", signif(fsn_res$pval,4))),
     cex=1.5, adj=0, font=2, family="Times New Roman")

text(x_left, y_bottom + line_height,
     "Rosenberg's fail-safe number:",
     cex=1.5, adj=0, font=2, family="Times New Roman")

text(x_left, y_bottom + 2*line_height,
     paste("Egger's test: p =", signif(egger_res$pval,4)),
     cex=1.5, adj=0, font=2, family="Times New Roman")

box(lwd = 1.5, col = "black")
dev.off()

canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/Shannon Bacteria.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("PNG saved to:", output_path, "\n")








library(data.table)
library(readxl)
library(metafor)
library(magick)

d1 <- read_xlsx('D:/BaiduNetdiskDownload/paper1/organic_fertilizer_conghui.xlsx', sheet = 3)
d1 <- as.data.table(d1)
d2 <- d1[!is.na(shannonft_mean) & !is.na(shannonfc_mean)]

CVt <- mean(d2$shannonft_sd / d2$shannonft_mean, na.rm=TRUE)
d2[is.na(shannonft_sd), shannonft_sd := shannonft_mean * 1.25 * CVt]

CVc <- mean(d2$shannonfc_sd / d2$shannonfc_mean, na.rm=TRUE)
d2[is.na(shannonfc_sd), shannonfc_sd := shannonfc_mean * 1.25 * CVc]

d02 <- escalc(
  measure="ROM",
  m1i=shannonft_mean, sd1i=shannonft_sd, n1i=replication,
  m2i=shannonfc_mean, sd2i=shannonfc_sd, n2i=replication,
  data=d2
)

d02 <- as.data.table(d02)

fit_all <- rma(yi = yi, vi = vi, data = d02, method = "REML")

egger_res <- regtest(fit_all, model = "lm")
fsn_res <- fsn(fit_all$yi, fit_all$vi)

temp_img <- tempfile(fileext = ".png")
png(temp_img, width = 2000, height = 2100, res = 300)

par(family = "Times New Roman", col = "black", mar = c(5,5,4,2))

x_max <- max(abs(d02$yi), na.rm=TRUE)
x_lim <- c(-1.05*x_max, 1.05*x_max)
y_max <- max(sqrt(d02$vi), na.rm=TRUE)
y_lim <- c(0, y_max*1.5)

funnel(
  fit_all,
  xlab = "Log Ratio of Means",
  ylab = "Standard Error",
  main = expression(bold("Funnel Plot - Shannon Fungi")),
  xlim = x_lim, ylim = y_lim,
  cex.main = 2.4, font.main = 2,
  cex.lab = 2.2, font.lab = 1,
  col = "black", pch = 16,
  shade = FALSE, legend = FALSE,
  level = 0.95
)

x_custom <- round(seq(x_lim[1], x_lim[2], length.out = 5), 2)
y_at <- seq(0, y_lim[2], length.out = 6)

axis(1, at = x_custom, labels = x_custom, cex.axis=1.8, family="Times New Roman")
axis(2, at = y_at, labels = round(y_at,2), cex.axis=1.8, family="Times New Roman")

usr <- par("usr")
x_left <- usr[1] + 0.02 * (usr[2]-usr[1])
y_bottom <- usr[3] + 0.05 * (usr[4]-usr[3])
line_height <- 0.07 * (usr[4]-usr[3])

text(x_left, y_bottom,
     paste0("N = ", fsn_res$fsn, "   P < ",
            ifelse(fsn_res$pval<0.0001,"0.0001", signif(fsn_res$pval,4))),
     cex=1.5, adj=0, font=2, family="Times New Roman")

text(x_left, y_bottom + line_height,
     "Rosenberg's fail-safe number:",
     cex=1.5, adj=0, font=2, family="Times New Roman")

text(x_left, y_bottom + 2*line_height,
     paste("Egger's test: p =", signif(egger_res$pval,4)),
     cex=1.5, adj=0, font=2, family="Times New Roman")

box(lwd = 1.5, col = "black")
dev.off()

canvas <- image_read(temp_img)
output_path <- "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/Shannon Fungi.png"
image_write(canvas, path = output_path, format = "png")
file.remove(temp_img)

cat("PNG saved to:", output_path, "\n")






library(cowplot)
library(ggplot2)
library(patchwork)
library(grid)
library(magick)

paths <- c(
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/MWD.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/BD.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/pH.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/SOC.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/CN.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/TN.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/NH4-N.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/NO3-N.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/AP.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/AK.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/MBC.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/MBN.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/Urea.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/Dehydrogenase.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/Acid phosphatase.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/Alkaline phosphatase.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/Catalase.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/β-glucosidase.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/Shannon Bacteria.png",
  "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/Shannon Fungi.png"
)

labels <- letters[1:length(paths)]

plots <- lapply(seq_along(paths), function(i) {
  ggdraw() +
    draw_image(paths[i]) +
    annotation_custom(
      grob = textGrob(
        labels[i],
        x = unit(0.02, "npc"),
        y = unit(0.98, "npc"),
        hjust = 0, vjust = 1,
        gp = gpar(fontsize = 10, fontface = "bold", col = "black")
      ),
      xmin = -Inf, xmax = Inf,
      ymin = -Inf, ymax = Inf
    )
})

final_plot <- wrap_plots(plots, ncol = 4, nrow = 5)

panel_rows <- 5
panel_height_cm <- 4.5   
total_height_cm <- panel_rows * panel_height_cm

ggsave(
  filename = "D:/BaiduNetdiskDownload/paper1/附件图/发表偏移图/总.png",
  plot = final_plot,
  width = 18,                 
  height = total_height_cm,   
  units = "cm",
  dpi = 300,
  bg = "transparent"
)
