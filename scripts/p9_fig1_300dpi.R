# P9 Fig.1 re-render at 300 dpi (no re-estimation: reads frozen coefficients)
# Input : results/main_eventstudy_coefficients.csv (produced by p9_main_eventstudy.R)
# Output: results/Fig1_eventstudy_300dpi.png, results/Fig1_eventstudy_300dpi.tif
res_dir <- Sys.getenv("P9_RESULTS")
es <- read.csv(file.path(res_dir, "main_eventstudy_coefficients.csv"), stringsAsFactors = FALSE)
es <- es[order(es$event_time), ]
att <- read.csv(file.path(res_dir, "main_att_summary.csv"), stringsAsFactors = FALSE)
att_coef <- att$att[1]

yl <- range(c(es$ci_lo, es$ci_hi, -0.05, 0.05))

draw <- function() {
  par(mar = c(5.0, 5.4, 2.0, 1.2), mgp = c(3.1, 0.8, 0), las = 1, tcl = -0.3,
      cex.axis = 0.95, cex.lab = 1.0)
  plot(es$event_time, es$coef,
       pch = 19, cex = 1.2, xaxt = "n", yaxt = "n",
       xlim = c(-5.5, 5.5), ylim = yl, bty = "n",
       xlab = "Years since the first Chinese supplier entered (t = 0)",
       ylab = "Log price difference (reference: t = -1)")
  axis(1, at = -5:5)
  axis(2)
  arrows(es$event_time, es$ci_lo, es$event_time, es$ci_hi,
         code = 3, angle = 90, length = 0.045, lwd = 1.2)
  abline(h = 0, lty = 2, col = "grey45")
  abline(v = -0.5, lty = 3, col = "grey75")
  abline(h = att_coef, lty = 4, col = "grey25")
  # reference period drawn last so the open symbol stays visible on the zero line
  points(-1, 0, pch = 21, cex = 1.7, bg = "white", col = "black", lwd = 1.2)
  legend("bottomleft", bty = "n", cex = 0.78,
         legend = c("Point estimate", "95% CI (clustered on vaccine)",
                    "Reference period, t = -1",
                    sprintf("Average over t = 0 to +5 (%.3f)", att_coef)),
         pch = c(19, NA, 21, NA), lty = c(NA, 1, NA, 4),
         pt.bg = c(NA, NA, "white", NA), col = c("black", "black", "black", "grey25"))
}

png(file.path(res_dir, "Fig1_eventstudy_300dpi.png"), width = 8.5, height = 5.4,
    units = "in", res = 300, type = "cairo", pointsize = 11)
draw(); dev.off()

tiff(file.path(res_dir, "Fig1_eventstudy_300dpi.tif"), width = 8.5, height = 5.4,
     units = "in", res = 300, compression = "lzw", pointsize = 11)
draw(); dev.off()

cat("WROTE:", file.path(res_dir, "Fig1_eventstudy_300dpi.png"), "\n")
cat("WROTE:", file.path(res_dir, "Fig1_eventstudy_300dpi.tif"), "\n")
