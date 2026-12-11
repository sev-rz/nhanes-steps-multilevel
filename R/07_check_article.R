# Checks that the numbers quoted in the article are the numbers in the result tables, after rounding.

## 0. Configuration ------------------------------------------------------------
source("R/common.R")

ARTICLE <- paste(readLines("article/article.tex", warn = FALSE), collapse = "\n")

f1    <- function(x) sprintf("%.1f", x)
f2    <- function(x) sprintf("%.2f", x)
pct   <- function(x, digits = 0) paste0(sprintf(paste0("%.", digits, "f"), 100 * x), "\\%")
comma <- function(x) formatC(round(x), format = "d", big.mark = ",")
ci2   <- function(x, lo, hi) sprintf("%s [%s, %s]", f2(x), f2(lo), f2(hi))
pci   <- function(x, lo, hi) sprintf("%s (%s to %s)", pct(x), pct(lo), pct(hi))

found <- character(0)
missing <- character(0)
expect <- function(...) {
  for (text in c(...)) {
    if (grepl(text, ARTICLE, fixed = TRUE)) found <<- c(found, text) else missing <<- c(missing, text)
  }
}
value <- function(table, key_col, key, col) table[get(key_col) == key][[col]]


## 1. Sample -------------------------------------------------------------------
flow <- read_table("sample_flow.csv")
expect(comma(flow$count))

ch <- read_table("characteristics.csv")
v <- function(q) value(ch, "quantity", q, "value")
expect(f1(v("valid days per participant, mean")), comma(v("participants with 7 valid days")),
       sprintf("%s (%s)", f1(v("age, mean")), f1(v("age, SD"))), pct(v("female, %") / 100, 1),
       sprintf("%s / %s", comma(v("2011-2012 cycle, participants")), comma(v("2013-2014 cycle, participants"))),
       sprintf("%s (%s to %s)", comma(v("steps per valid day, median")), comma(v("steps per valid day, Q1")),
               comma(v("steps per valid day, Q3"))),
       pct(v("weekend days, %") / 100, 1))

checks <- read_table("data_checks.csv")
stopifnot(checks$value[1] == 0, checks$value[2] == checks$value[3], checks$value[5] == 0)
expect(comma(checks$value[2]), sprintf("%d participant-days", checks$value[4]))

wk <- read_table("weekday_check.csv")
expect(sprintf("%s and %s", comma(wk[weekday == 1, steps_07_09]), comma(wk[weekday == 7, steps_07_09])),
       sprintf("%s to %s", comma(min(wk[weekday %in% 2:6, steps_07_09])), comma(max(wk[weekday %in% 2:6, steps_07_09]))))

ex <- read_table("exploratory.csv")
e <- function(q) value(ex, "quantity", q, "value")
expect(sprintf("mean of %s steps per valid day (SD %s)", comma(e("steps per valid day, mean")), comma(e("steps per valid day, SD"))),
       sprintf("skewness of %s", f2(e("steps per valid day, skewness"))),
       sprintf("median of %s hours of wake wear", f2(e("wake wear hours per valid day, median"))),
       sprintf("correlated at %s", f2(e("participant mean against participant SD of daily steps, correlation"))))

bw <- read_table("steps_by_weekday.csv")
expect(sprintf("Weekdays averaged %s to %s steps, Saturdays %s and Sundays %s",
               comma(min(bw[weekday %in% 2:6, mean_steps])), comma(max(bw[weekday %in% 2:6, mean_steps])),
               comma(bw[weekday == 7, mean_steps]), comma(bw[weekday == 1, mean_steps])))

sel <- read_table("selection.csv")
out <- sel[analysed == FALSE]
inn <- sel[analysed == TRUE]
expect(sprintf("The %s adults excluded", comma(out$participants)),
       sprintf("(mean age %s against %s years)", f1(out$age), f1(inn$age)),
       sprintf("(%s against %s)", pct(out$female / 100, 1), pct(inn$female / 100, 1)),
       sprintf("on average %d years younger", round(inn$age - out$age)))

mc <- read_table("model_checks.csv")
expect(sprintf("(skewness %s and %s)", f2(mc$value[1]), f2(mc$value[2])),
       sprintf("(skewness $-%s$)", f2(-mc$value[4])), sprintf("left-skewed ($-%s$)", f2(-mc$value[3])))
stopifnot(mc$value[1] > 0, mc$value[2] > 0, mc$value[3] < 0, mc$value[4] < 0)

## 2. Step 1 -------------------------------------------------------------------
icc <- read_table("icc.csv")
main <- icc[1]
expect(sprintf("%s (95\\%% CI %s to %s)", f2(main$icc), f2(main$lo), f2(main$hi)),
       sprintf("%s steps", comma(1000 * sqrt(main$var_person))), sprintf("%s steps", comma(1000 * sqrt(main$var_day))),
       sprintf("%s fewer steps", comma(-1000 * main$weekend)),
       sprintf("%d days give a reliability of 0.8 and %d days a reliability of 0.9", main$days_for_0.8, main$days_for_0.9),
       sprintf("%s on the original scale and %s on the log scale", f2(main$icc), f2(icc[2]$icc)),
       ci2(main$icc, main$lo, main$hi), ci2(1 - main$icc, 1 - main$hi, 1 - main$lo))
stopifnot(spearman_brown(main$icc, 7) > 0.9)

sh <- read_table("split_half.csv")
expect(sprintf("%s (95\\%% CI %s to %s)", f2(sh$observed), f2(sh$lo), f2(sh$hi)), comma(sh$participants),
       sprintf("against %s predicted from the intraclass correlation of the same days", f2(sh$predicted)),
       sprintf("(%s against %s)", f2(sh$observed), f2(sh$predicted)),
       sprintf("a difference of $-%s$ (95\\%% CI $-%s$ to $-%s$)", f2(-sh$gap), f2(-sh$gap_lo), f2(-sh$gap_hi)),
       sprintf("or %d and %d days at the lower end", main$days_for_0.8_at_lo, main$days_for_0.9_at_lo))
stopifnot(sh$gap_hi < 0, sh$lo > 0.8)


## 3. Step 2 -------------------------------------------------------------------
hs <- read_table("three_level_sample.csv")
expect(comma(hs$hours), pct(hs$zero_share, 1), pct(hs$missing_share, 1))

tl <- read_table("three_level.csv")
r <- function(comp) tl[component == comp]
expect(sprintf("%s of the total variance of log hourly steps (95\\%% CI %s to %s)",
               pct(r("rhythm")$share), pct(r("rhythm")$share_lo), pct(r("rhythm")$share_hi)),
       pci(r("person")$share_without_rhythm, r("person")$lo_without_rhythm, r("person")$hi_without_rhythm),
       pci(r("day")$share_without_rhythm, r("day")$lo_without_rhythm, r("day")$hi_without_rhythm),
       pci(r("hour")$share_without_rhythm, r("hour")$lo_without_rhythm, r("hour")$hi_without_rhythm),
       sprintf("%s between participants, %s between days and %s within the day",
               pct(r("person")$share_without_rhythm), pct(r("day")$share_without_rhythm), pct(r("hour")$share_without_rhythm)),
       f2(r("person")$variance / (r("person")$variance + r("day")$variance)))
for (comp in c("rhythm", "person", "day", "hour")) {
  expect(ci2(r(comp)$share, r(comp)$share_lo, r(comp)$share_hi))
  if (comp != "rhythm") expect(ci2(r(comp)$share_without_rhythm, r(comp)$lo_without_rhythm, r(comp)$hi_without_rhythm))
}


## 4. Step 3 -------------------------------------------------------------------
ms <- read_table("mfpca_sample.csv")
expect(comma(ms$days), pct(ms$share_of_valid_days, 1), comma(ms$participants))

lv <- read_table("mfpca_levels.csv")
l <- function(comp) lv[grepl(comp, component)]
for (comp in c("^person", "^day", "^noise", "rho_w")) expect(ci2(l(comp)$share, l(comp)$lo, l(comp)$hi))
expect(pci(l("^person")$share, l("^person")$lo, l("^person")$hi), pci(l("^day")$share, l("^day")$lo, l("^day")$hi),
       pci(l("^noise")$share, l("^noise")$lo, l("^noise")$hi),
       sprintf("$\\rho_W=%s$ (%s to %s)", f2(l("rho_w")$share), f2(l("rho_w")$lo), f2(l("rho_w")$hi)),
       sprintf("placed %s at the participant level", pct(l("^person")$share)),
       sprintf("(%s and %s in the main fit)", pct(l("^day")$share), pct(l("^noise")$share)))

kn <- read_table("mfpca_knots.csv")
k <- function(n) kn[knots == n]
expect(sprintf("with 8 and 16 knots %s and %s, while the day share moved from %s to %s, the noise share from %s to %s and $\\rho_W$ from %s to %s",
               pct(k(8)$person), pct(k(16)$person), pct(k(8)$day), pct(k(16)$day), pct(k(8)$noise), pct(k(16)$noise),
               f2(k(8)$rho_w), f2(k(16)$rho_w)),
       sprintf("(%.0f to %s with other smoothing", 100 * k(8)$person, pct(k(16)$person)),
       sprintf("Our $\\rho_W$ ranged from %s to %s", f2(k(16)$rho_w), f2(k(8)$rho_w)))
for (n in kn$knots) expect(sprintf("%d%s & %.3f & %.3f & %.3f & %.3f", n, if (n == 12) " (main)" else "",
                                    k(n)$person, k(n)$day, k(n)$noise, k(n)$rho_w))

ds <- read_table("day_structure.csv")
lags <- read_table("day_lag_correlation.csv")
pc <- read_table("day_pair_correlation.csv")
g <- function(x) pc[group == x, correlation]
expect(sprintf("Two weekdays of the same participant correlated at %s, but a weekday and a weekend day only at %s",
               f2(g("weekday and weekday")), f2(g("weekday and weekend"))),
       sprintf("from %s for adjacent valid days to %s for days five valid days apart", f2(g("lag 1")), f2(g("lag 5"))),
       sprintf("Without smoothing it was %s", pct(ds$value[1])), sprintf("%s without smoothing)", pct(ds$value[1])),
       sprintf("was %s of their variance, against %s for the participant deviations", f2(ds$value[3]), f2(ds$value[2])),
       sprintf("(%s one hour apart, close to zero beyond four hours)", f2(lags$correlation[1])),
       sprintf("correlated at %s between hours one hour apart, %s two hours apart and %s four hours apart",
               f2(lags$correlation[1]), f2(lags$correlation[2]), f2(lags$correlation[4])))
stopifnot(abs(lags$correlation[5:6]) < 0.03, ds$value[3] < ds$value[2])

bh <- read_table("mfpca_by_hour.csv")
bh[, total := person + day + noise]
sp <- read_table("split_half_by_hour.csv")
range_days <- function(hours) range(c(bh[hour %in% hours, days_raw], sp[hour %in% hours, days_for_0.8]))
expect(sprintf("by at most %s of the raw value", pct(max(abs(bh$person / bh$person_unsmoothed - 1)))),
       sprintf("up to %s above the observed one", pct(max(bh[hour %in% 0:4, total / observed - 1]))),
       sprintf("would have asked for up to %d days at night", max(bh$days_for_0.8)),
       sprintf("ranged from %s at %02d:00 to %s at %02d:00", f2(min(bh$reliability_raw)), bh[which.min(reliability_raw), hour],
               f2(max(bh$reliability_raw)), bh[which.max(reliability_raw), hour]),
       sprintf("%d to %d days are needed between 06:00 and 10:00, %d to %d in the afternoon and %d to %d between 00:00 and 05:00",
               range_days(6:9)[1], range_days(6:9)[2], range_days(12:17)[1], range_days(12:17)[2], range_days(0:4)[1], range_days(0:4)[2]),
       sprintf("up to %d at night", range_days(0:4)[2]),
       sprintf("reliability of %s to %s, so %d to %d days are needed in the morning and up to %d at night",
               f2(min(bh$reliability_raw)), f2(max(bh$reliability_raw)), range_days(6:9)[1], range_days(6:9)[2], range_days(0:4)[2]),
       sprintf("needs %d to %d days", range_days(6:9)[1], range_days(0:4)[2]))
stopifnot(all(sp$days_for_0.8 - bh$days_raw >= 0), all(sp$days_for_0.8 - bh$days_raw <= 2), all(bh[!hour %in% 5:9, days_raw] > 7))

shapes <- unique(read_table("mfpca_shapes.csv")[, .(level, pc, fve)])
expect(sprintf("(%s of the participant-level variance)", pct(shapes[level == "person" & pc == 1, fve])),
       sprintf("The second (%s)", pct(shapes[level == "person" & pc == 2, fve])),
       sprintf("the first component (%s)", pct(shapes[level == "day" & pc == 1, fve])),
       sprintf("the second (%s)", pct(shapes[level == "day" & pc == 2, fve])),
       sprintf("explain only %s of the day-level variance", pct(sum(shapes[level == "day", fve]))))

pooled <- read_table("pooled_fpca.csv")
expect(pct(pooled$value[1], 1), sprintf("first participant component was %s", f2(pooled$value[2])),
       sprintf("first day component %s", f2(pooled$value[3])))


## 5. Sensitivity --------------------------------------------------------------
sens <- read_table("sensitivity.csv")
labels <- c("Main analysis", "Other valid-day rule", "At least 4 valid days", "2011--2012 only", "2013--2014 only",
            "Aged 20--39", "Aged 40--59", "Aged 60 and older")
for (r in seq_len(nrow(sens))) {
  expect(sprintf("%s & %s & %.3f & %.3f & %.3f", labels[r], comma(sens$participants[r]), sens$icc_daily[r],
                 sens$person[r], sens$mfpca_person[r]))
}
expect(sprintf("%s participants with %s days", comma(sens$participants[2]), comma(sens$days[2])),
       sprintf("intraclass correlation was %.3f and the step 3 participant share %.3f", sens$icc_daily[2], sens$mfpca_person[2]),
       sprintf("intraclass correlations of %.3f and %.3f and step 3 participant shares of %.3f and %.3f",
               sens$icc_daily[4], sens$icc_daily[5], sens$mfpca_person[4], sens$mfpca_person[5]))
main_row <- sens[sample == "main analysis"]
four <- sens[sample == "at least 4 valid days"]
stopifnot(all(abs(unlist(four[, .(icc_daily, person, day, hour, mfpca_person, rho_w)]) -
                  unlist(main_row[, .(icc_daily, person, day, hour, mfpca_person, rho_w)])) < 0.01),
          all(sens$days_for_0.8[1:5] == 3))

ag <- read_table("age_groups.csv")
a <- function(q) ag[quantity == q]
ci <- function(q) sprintf("%s (%s to %s)", f2(a(q)$estimate), f2(a(q)$lo), f2(a(q)$hi))
s_age <- function(x) sens[sample == x]
expect(sprintf("%s (95\\%% CI %s to %s) in adults aged 20 to 39", f2(a("daily ICC, 20-39")$estimate), f2(a("daily ICC, 20-39")$lo), f2(a("daily ICC, 20-39")$hi)),
       sprintf("%s in those aged 40 to 59, and %s", f2(s_age("aged 40-59")$icc_daily), ci("daily ICC, 60 and older")),
       sprintf("a difference of %s", ci("daily ICC, older minus younger")),
       sprintf("needs %d days in the youngest group and %d in the oldest", s_age("aged 20-39")$days_for_0.8, s_age("aged 60 and older")$days_for_0.8),
       sprintf("from %s to %s and %s, a difference of %s", f2(s_age("aged 20-39")$raw_person), f2(s_age("aged 40-59")$raw_person),
               f2(s_age("aged 60 and older")$raw_person), ci("hourly participant share, older minus younger")),
       sprintf("from %s for daily totals in adults aged 20 to 39 to %s in those aged 60 or older",
               f2(s_age("aged 20-39")$icc_daily), f2(s_age("aged 60 and older")$icc_daily)),
       sprintf("two for adults aged 60 or older and four for those aged 20 to 39"))
stopifnot(s_age("aged 60 and older")$days_for_0.8 == 2, s_age("aged 20-39")$days_for_0.8 == 4, a("daily ICC, older minus younger")$lo > 0,
          a("hourly participant share, older minus younger")$lo > 0, all(diff(sens[6:8, icc_daily]) > 0))


## 6. Report -------------------------------------------------------------------
cat("numbers found in the article:", length(found), "\n")
if (length(missing) > 0) {
  cat("NOT found in the article:\n")
  writeLines(paste(" ", missing))
}
stopifnot(length(missing) == 0)
