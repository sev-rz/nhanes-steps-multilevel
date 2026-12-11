# Figures 1 and 2 of the article and supplementary figures S1 and S2, in base R graphics with R's default look.

## 0. Configuration ------------------------------------------------------------
source("R/common.R")

FIG_DIR <- "figures"
HOURS   <- 0:23 + 0.5   # an hour is drawn at its middle

# The article's colours (article/style.tex): ink, the teal accent, the grey of its rules, and a light tint of the
# accent. Participant is always teal and the day level always grey.
INK    <- "#1E1E1E"
TEAL   <- "#1F6F5C"
GREY   <- "#9AA5AE"
LIGHT  <- "#D3E3DD"
LINES  <- c(INK, TEAL, GREY)

dir.create(FIG_DIR, showWarnings = FALSE)

open_figure <- function(name, width, height, panels = c(1, 1)) {
  cairo_pdf(file.path(FIG_DIR, paste0(name, ".pdf")), width = width, height = height, pointsize = 12)
  par(mfrow = panels, mar = c(4, 4, 2.5, 1), fg = INK, col.axis = INK, col.lab = INK, col.main = INK)
}

hour_axis <- function() axis(1, at = seq(0, 24, 6), labels = sprintf("%02d:00", seq(0, 24, 6)))

hour_matplot <- function(y, ylab, main, ...) {
  matplot(HOURS, y, type = "l", xlim = c(0, 24), xaxt = "n", xlab = "Time of day", ylab = ylab, main = main, ...)
  hour_axis()
}

# Eigenvector signs are arbitrary; each shape is drawn with a positive sum.
positive <- function(v) if (sum(v) < 0) -v else v


## 1. Fig. S1: the data ---------------------------------------------------------
days <- read_data("days")
hh   <- read_data("hours_main")
main <- select_days(days, days$main_rule)

person_means <- main[n_valid == 7, .(mean_steps = mean(steps)), by = SEQN]
example_id <- person_means[which.min(abs(mean_steps - median(mean_steps))), SEQN]
example <- dcast(hh[SEQN == example_id], hour ~ day, value.var = "steps")[data.table(hour = 0:23), on = "hour"]
example_days <- as.matrix(example[, -"hour"])

open_figure("S1_data", 7.2, 2.8, c(1, 3))
hour_matplot(example_days, "Steps per hour", "(a) One participant, 7 valid days", lty = 1, col = GREY,
             ylim = c(0, 1.4 * max(example_days, na.rm = TRUE)))
lines(HOURS, rowMeans(example_days, na.rm = TRUE), lwd = 2, col = TEAL)
legend("topleft", c("one day", "mean of 7 days"), col = c(GREY, TEAL), lwd = c(1, 2))

hist(main$steps / 1000, breaks = 60, col = LIGHT, main = "(b) Daily totals, all valid days",
     xlab = "Steps per valid day (thousands)", ylab = "Days")

profile <- dcast(hh[, .(y = mean(y)), by = .(hour, weekend)], hour ~ weekend, value.var = "y")
hour_matplot(profile[, .(`FALSE`, `TRUE`)], "Mean log(1 + steps per hour)", "(c) Shared daily rhythm",
             lty = 1:2, lwd = 1.5, col = c(INK, TEAL))
legend("bottom", c("weekday", "weekend"), lty = 1:2, lwd = 1.5, col = c(INK, TEAL))
invisible(dev.off())


## 2. Fig. 1: shares of variance in the three steps ----------------------------
icc   <- read_table("icc.csv")[1]
three <- read_table("three_level.csv")
mf    <- read_table("mfpca_levels.csv")

shares <- cbind(
  "Step 1: daily totals"          = c(icc$icc, 1 - icc$icc, 0),
  "Step 2: hourly, intercepts"    = three[match(c("person", "day", "hour"), component), share_without_rhythm],
  "Step 3: hourly profile, MFPCA" = mf[match(c("participant", "day", "within_day"), component), share])

open_figure("fig1_shares", 6.4, 2.9)
par(mar = c(4, 12, 3, 1))
mid <- barplot(shares[, 3:1], horiz = TRUE, las = 1, xlim = c(0, 1), xlab = "Share of variance",
               col = c(TEAL, GREY, LIGHT), legend.text = c("Participant", "Between days", "Within day"),
               args.legend = list(x = "top", horiz = TRUE, inset = c(0, -0.3), xpd = NA))
starts <- apply(shares[, 3:1], 2, function(s) cumsum(s) - s / 2)
labels <- ifelse(shares[, 3:1] >= 0.04, sprintf("%.2f", shares[, 3:1]), "")
text(starts, rep(mid, each = 3), labels, col = c("white", INK, INK))
invisible(dev.off())


## 3. Fig. 2: the levels at each hour ------------------------------------------
by_hour    <- read_table("mfpca_by_hour.csv")
split_hour <- read_table("split_half_by_hour.csv")

open_figure("fig2_by_hour", 7.0, 3.2, c(1, 2))
hour_matplot(by_hour[, .(observed, person, within_person)], "Variance of log(1 + steps per hour)",
             "(a) Variance by hour", lty = 1:3, lwd = 1.5, col = LINES, ylim = c(0, 1.3 * max(by_hour$observed)))
legend("topright", c("total", "participant", "day to day"), lty = 1:3, lwd = 1.5, col = LINES, cex = 0.85)

plot(HOURS, by_hour$reliability, type = "n", xlim = c(0, 24), ylim = c(0, 0.7), xaxt = "n",
     xlab = "Time of day", ylab = "Reliability of one day's value", main = "(b) Reliability by hour")
hour_axis()
polygon(c(HOURS, rev(HOURS)), c(by_hour$reliability_lo, rev(by_hour$reliability_hi)), col = LIGHT, border = NA)
lines(HOURS, by_hour$reliability, lwd = 1.5, col = TEAL)
points(HOURS, split_hour$one_day, col = INK)
abline(h = icc$icc, lty = 2, col = GREY)   # one day's total steps, step 1
text(0.3, icc$icc, "one day's total (step 1)", adj = c(0, -0.5), cex = 0.85)
legend("bottomright", c("participant / total variance", "split-half, 3 vs 3 days"),
       lty = c(1, NA), lwd = c(1.5, NA), pch = c(NA, 1), col = c(TEAL, INK), cex = 0.85)
invisible(dev.off())


## 4. Fig. S2: shapes at each level ---------------------------------------------
shapes <- read_table("mfpca_shapes.csv")
pooled <- read_table("pooled_shapes.csv")
ylim   <- c(min(shapes$value) - 0.6 * diff(range(shapes$value)), max(shapes$value))

shape_panel <- function(lev, main) {
  s <- shapes[level == lev]
  hour_matplot(sapply(1:3, function(k) positive(s[pc == k, value])), "Eigenvector", main,
               lty = 1:3, lwd = 1.5, col = LINES, ylim = ylim)
  abline(h = 0, col = "grey80")
  legend("bottomleft", sprintf("PC%d (%.0f%%)", 1:3, 100 * unique(s[, .(pc, fve)])$fve), lty = 1:3, lwd = 1.5,
         col = LINES)
}

open_figure("S2_shapes", 7.2, 2.8, c(1, 3))
shape_panel("person", "(a) Participant level")
shape_panel("day", "(b) Day level")
hour_matplot(cbind(positive(pooled$pc1), positive(shapes[level == "person" & pc == 1, value]),
                   positive(shapes[level == "day" & pc == 1, value])),
             "Eigenvector", "(c) Pooled FPCA against MFPCA", lty = 1:3, lwd = 1.5, col = LINES, ylim = ylim)
abline(h = 0, col = "grey80")
legend("bottomleft", c("pooled FPCA PC1", "participant PC1", "day PC1"), lty = 1:3, lwd = 1.5, col = LINES)
invisible(dev.off())
