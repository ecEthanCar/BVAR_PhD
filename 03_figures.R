# =============================================================================
# 03_figures.R
# All figures. Reads saved results, so no models are re-estimated.
# Needs Y_small_ts.rds (01_data.R), rmsfe_comparison.rds and
# lambda_sensitivity.rds (02_analysis.R).
# =============================================================================

Y_small_ts       <- readRDS("Y_small_ts.rds")
rmsfe_comparison <- readRDS("rmsfe_comparison.rds")
rel_rmsfe        <- readRDS("lambda_sensitivity.rds")

lambda_grid <- as.numeric(sub("lambda=", "", dimnames(rel_rmsfe)[[1]]))
h_show      <- as.integer(sub("h", "", dimnames(rel_rmsfe)[[3]]))

fig_w <- 7.6
fig_h <- 4.5
text_s <- 0.8

# -----------------------------------------------------------------------------
# Figure 1.1: transformed series
# -----------------------------------------------------------------------------
png("figure1.1final.png", width = fig_w, height = fig_h, units = "in", res = 300)
par(mfrow = c(1, 3), mar = c(4, 4, 2, 1))
par(cex = text_s)
for (i in 1:3) {
  plot(Y_small_ts[, i], main = colnames(Y_small_ts)[i],
       ylab = "Value", xlab = "Year", type = "l")
}
dev.off()
png("figure1.2final.png", width = fig_w, height = fig_h, units = "in", res = 300)
par(mfrow = c(1, 3),
    mar = c(4, 4, 3, 1),
    cex.main = 1)
par(cex = text_s)
for (i in 1:3) {
  acf(Y_small_ts[, i],
      main = paste("ACF:", colnames(Y_small_ts)[i]),
      cex.main = 1)
}
dev.off()

# -----------------------------------------------------------------------------
# Figure 2: RMSFE by horizon
# -----------------------------------------------------------------------------
png("figure2final.png", width = fig_w, height = fig_h, units = "in", res = 300)
par(mfrow = c(1, 3), mar = c(4, 4, 2, 1))
par(cex = text_s)
for (v in 1:3) {
  matplot(1:24, t(rmsfe_comparison[, v, ]), type = "l", lty = 1, col = 1:3,
          xlab = "Horizon", ylab = "RMSFE",
          main = colnames(Y_small_ts)[v])
  legend("topleft", legend = c("BVAR", "VAR", "Random\nwalk (drift)"),
         col = 1:3, lty = 1, bty = "n")
}
dev.off()

# -----------------------------------------------------------------------------
# Figure 3: lambda sensitivity
# -----------------------------------------------------------------------------
png("figure3_lambda.png", width = fig_w, height = fig_h, units = "in", res = 300)
par(mfrow = c(1, 3), mar = c(4, 4, 2, 1))
par(cex = text_s)
for (v in 1:3) {
  matplot(lambda_grid, rel_rmsfe[, v, ], type = "l", lty = 1, lwd = 1.5, col = 1:4,
          log = "x", xlab = "lambda (log scale)",
          ylab = "RMSFE relative to random walk",
          main = colnames(Y_small_ts)[v])
  abline(h = 1, lty = 2, col = "grey50")
  legend("topleft", legend = paste("h =", h_show), col = 1:4,
         lty = 1, lwd = 1.5, bty = "n")
}
dev.off()