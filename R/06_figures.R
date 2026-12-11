# Figures 1 and 2 of the article and supplementary figures S1 to S3, in base R graphics.

## 0. Configuration ------------------------------------------------------------
source("R/common.R")

FIG_DIR    <- "figures"
FONT       <- "Avenir Next"
LEVEL_COL  <- c(person = "#1F6F5C", day = "#D9822B", within = "grey60")
LEVEL_NAME <- c(person = "Participant", day = "Day within participant", within = "Within day")
HOURS      <- 0:23 + 0.5   # an hour is drawn at its middle

dir.create(FIG_DIR, showWarnings = FALSE)


open_figure <- function(name, width, height, panels = matrix(1), ...) {
  cairo_pdf(file.path(FIG_DIR, paste0(name, ".pdf")), width = width, height = height,
            pointsize = 9, family = FONT)
  layout(panels, ...)
  par(cex = 1, cex.axis = 0.9, cex.main = 1.05, tcl = -0.35,
      mar = c(3.4, 3.4, 2.2, 0.8), mgp = c(2.2, 0.7, 0))
}

close_figure <- function() invisible(dev.off())

panel_title <- function(letter, title = "") {
  title(main = title, line = 0.8)
  mtext(letter, side = 3, line = 0.8, at = grconvertX(0.01, "nfc", "user"), adj = 0, font = 2, cex = 1.1)
}

band <- function(x, lo, hi) polygon(c(x, rev(x)), c(lo, rev(hi)), col = "grey85", border = NA)

hour_axis <- function() axis(1, at = seq(0, 24, 6), labels = sprintf("%02d:00", seq(0, 24, 6)))

hour_plot <- function(ylim, ylab, ...) {
  plot(NA, xlim = c(0, 24), ylim = ylim, xaxt = "n", xlab = "Time of day", ylab = ylab, ...)
  hour_axis()
}

# Eigenfunction signs are arbitrary; each shape is drawn with a positive sum.
positive <- function(v) if (sum(v) < 0) -v else v


## 1. Fig. S1: the data ---------------------------------------------------------
days <- read_data("days")
hh   <- read_data("hours_main")
main <- select_days(days, days$main_rule)

person_means <- main[n_valid == 7, .(mean_steps = mean(steps)), by = SEQN]
example_id <- person_means[which.min(abs(mean_steps - median(mean_steps))), SEQN]
example <- hh[SEQN == example_id]

open_figure("S1_data", 7.2, 2.6, matrix(1:3, 1))
hour_plot(c(0, 1.3 * max(example$steps)), "Steps per hour")
for (d in unique(example$day)) lines(example[day == d, hour] + 0.5, example[day == d, steps], col = "grey60")
lines(HOURS, example[, mean(steps), by = hour][order(hour), V1], lwd = 2)
legend("topleft", c("one day", "mean of 7 days"), col = c("grey60", "black"), lwd = c(1, 2), bty = "n", cex = 0.9)
panel_title("a", "One participant, 7 valid days")

hist(main$steps / 1000, breaks = 60, col = "grey85", border = "grey40", main = "",
     xlab = "Steps per valid day (thousands)", ylab = "Days")
panel_title("b", "Daily totals, all valid days")

profile <- hh[, .(y = mean(y)), by = .(hour, weekend)][order(weekend, hour)]
hour_plot(range(profile$y), "Mean log(1 + steps per hour)")
lines(HOURS, profile[weekend == FALSE, y], col = "#1F6F5C")
lines(HOURS, profile[weekend == TRUE, y], col = "#D9822B", lty = 2)
legend("bottom", c("weekday", "weekend"), col = c("#1F6F5C", "#D9822B"), lty = 1:2, bty = "n", cex = 0.9)
panel_title("c", "Shared daily rhythm")
close_figure()


## 2. Fig. 1: shares of variance in the three steps ----------------------------
icc   <- read_table("icc.csv")[1]
three <- read_table("three_level.csv")
mf    <- read_table("mfpca_levels.csv")

shares <- cbind(
  "Step 1: daily totals"          = c(icc$icc, 1 - icc$icc, 0),
  "Step 2: hourly, intercepts"    = three[match(c("person", "day", "hour"), component), share_without_rhythm],
  "Step 3: hourly profile, MFPCA" = mf[match(c("person", "day", "noise"), component), share])
rownames(shares) <- names(LEVEL_COL)

open_figure("fig1_shares", 6.4, 2.9)
par(mar = c(3.4, 12.5, 2.4, 0.8))
mid <- barplot(shares[, 3:1], horiz = TRUE, col = LEVEL_COL, border = "white", las = 1, xlim = c(0, 1),
               xlab = "Share of variance")
starts <- apply(shares[, 3:1], 2, function(s) cumsum(s) - s / 2)
labels <- ifelse(shares[, 3:1] >= 0.04, sprintf("%.2f", shares[, 3:1]), "")
text(starts, rep(mid, each = 3), labels, col = "white", font = 2)
legend(0.5, par("usr")[4], LEVEL_NAME, fill = LEVEL_COL, border = "white", horiz = TRUE, bty = "n", cex = 0.9,
       xjust = 0.5, yjust = 0, xpd = NA)
close_figure()


## 3. Fig. 2: the levels at each hour ------------------------------------------
by_hour <- read_table("mfpca_by_hour.csv")

open_figure("fig2_by_hour", 7.0, 2.9, matrix(1:2, 1))
hour_plot(c(0, 1.55 * max(by_hour$observed, by_hour$person + by_hour$day + by_hour$noise)),
          "Variance of log(1 + steps per hour)")
lines(HOURS, by_hour$person, col = LEVEL_COL["person"], lwd = 1.5)
lines(HOURS, by_hour$day, col = LEVEL_COL["day"], lwd = 1.5, lty = 2)
abline(h = by_hour$noise[1], col = LEVEL_COL["within"], lwd = 1.5, lty = 3)
lines(HOURS, by_hour$person + by_hour$day + by_hour$noise, lwd = 1)
points(HOURS, by_hour$observed, pch = 16, cex = 0.6)
points(HOURS, by_hour$person_unsmoothed, pch = 1, cex = 0.7, col = LEVEL_COL["person"])
legend("top", c("participant", "day", "within day (noise)", "model total", "observed variance",
                "participant, unsmoothed"),
       col = c(LEVEL_COL, "black", "black", LEVEL_COL["person"]), lty = c(1, 2, 3, 1, NA, NA),
       pch = c(NA, NA, NA, NA, 16, 1), lwd = c(1.5, 1.5, 1.5, 1, NA, NA), bty = "n", cex = 0.8, ncol = 2)
panel_title("a", "Variance components by hour")

split_hour <- read_table("split_half_by_hour.csv")
hour_plot(c(0, 0.6), "Reliability of one day's value")
lines(HOURS, by_hour$reliability_raw, lwd = 1.5)
points(HOURS, split_hour$one_day, pch = 16, cex = 0.7)
legend("bottomright", c("raw participant variance / observed variance", "first 3 vs next 3 days"),
       lty = c(1, NA), pch = c(NA, 16), lwd = c(1.5, NA), bty = "n", cex = 0.85)
panel_title("b", "Reliability of one day by hour")
close_figure()


## 4. Fig. S2: shapes at each level ---------------------------------------------
shapes <- read_table("mfpca_shapes.csv")
pooled <- read_table("pooled_shapes.csv")
pc_lty <- 1:3
pc_col <- c("black", "#1F6F5C", "#D9822B")

shape_panel <- function(lev, letter, title) {
  s <- shapes[level == lev]
  hour_plot(c(min(shapes$value) - 2.6, max(shapes$value)), "Eigenfunction")
  abline(h = 0, col = "grey70")
  for (k in 1:3) lines(HOURS, positive(s[pc == k, value]), lty = pc_lty[k], col = pc_col[k], lwd = 1.5)
  fve <- unique(s[, .(pc, fve)])$fve
  legend("bottomleft", sprintf("PC%d (%.0f%%)", 1:3, 100 * fve), lty = pc_lty, col = pc_col, lwd = 1.5,
         bty = "n", cex = 0.8)
  panel_title(letter, title)
}

open_figure("S2_shapes", 7.2, 2.6, matrix(1:3, 1))
shape_panel("person", "a", "Participant level")
shape_panel("day", "b", "Day level")
hour_plot(range(shapes$value), "Eigenfunction")
abline(h = 0, col = "grey70")
lines(HOURS, positive(pooled$pc1) * sqrt(24), lwd = 2.5, col = "grey60")   # unit norm on [0, 1], as refund scales
lines(HOURS, positive(shapes[level == "person" & pc == 1, value]), col = LEVEL_COL["person"], lwd = 1.5)
lines(HOURS, positive(shapes[level == "day" & pc == 1, value]), col = LEVEL_COL["day"], lwd = 1.5, lty = 2)
legend("bottomleft", c("pooled FPCA PC1", "participant PC1", "day PC1"), col = c("grey60", LEVEL_COL[1:2]),
       lty = c(1, 1, 2), lwd = c(2.5, 1.5, 1.5), bty = "n", cex = 0.85)
panel_title("c", "Pooled FPCA against MFPCA")
close_figure()


## 5. Fig. S3: reliability and sensitivity --------------------------------------
reliability <- read_table("reliability_curve.csv")
split_half  <- read_table("split_half.csv")
sens        <- read_table("sensitivity.csv")

open_figure("S3_reliability", 7.0, 2.9, matrix(1:2, 1), widths = c(1, 1.25))
plot(NA, xlim = range(reliability$days), ylim = c(0.5, 1), xlab = "Number of valid days averaged",
     ylab = "Reliability of the mean daily steps")
band(reliability$days, reliability$lo, reliability$hi)
lines(reliability$days, reliability$reliability, lwd = 1.5)
abline(h = c(0.8, 0.9), lty = 3)
arrows(split_half$days_each, split_half$lo, split_half$days_each, split_half$hi, angle = 90, code = 3, length = 0.03)
points(split_half$days_each, split_half$observed, pch = 16)
points(split_half$days_each, split_half$predicted, pch = 1)
legend("bottomright", c("Spearman-Brown from the ICC", "first 3 days vs next 3 days", "prediction from the same days"),
       lty = c(1, NA, NA), pch = c(NA, 16, 1), lwd = c(1.5, NA, NA), bty = "n", cex = 0.85)
panel_title("a", "How many days are needed")

par(mar = c(3.4, 11.5, 2.2, 0.8))
y <- rev(seq_len(nrow(sens)))
plot(NA, xlim = c(0, 1), ylim = c(0.5, nrow(sens) + 2.3), yaxt = "n", ylab = "", xlab = "Participant share")
axis(2, at = y, labels = sens$sample, las = 1, tick = FALSE)
points(sens$icc_daily, y, pch = 16)
points(sens$mfpca_person, y, pch = 17, col = "#1F6F5C")
points(sens$person, y, pch = 15, col = "#D9822B")
legend("top", c("step 1: ICC of daily steps", "step 2: hourly intercepts", "step 3: MFPCA participant share"),
       pch = c(16, 15, 17), col = c("black", "#D9822B", "#1F6F5C"), bty = "n", cex = 0.85)
panel_title("b", "Sensitivity analyses")
close_figure()
