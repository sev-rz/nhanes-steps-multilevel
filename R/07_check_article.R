# Checks that the numbers quoted in the article are the numbers in the result tables, after rounding.

## 0. Configuration ------------------------------------------------------------
source("R/common.R")

ARTICLE <- paste(readLines("article/article.tex", warn = FALSE), collapse = "\n")

f1    <- function(x) sprintf("%.1f", x)
f2    <- function(x) sprintf("%.2f", x)
pct   <- function(x, digits = 0) paste0(sprintf(paste0("%.", digits, "f"), 100 * x), "\\%")
comma <- function(x) formatC(round(x), format = "d", big.mark = ",")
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
       sprintf("%s on the original scale and %s on the log scale", f2(main$icc), f2(icc[2]$icc)))
stopifnot(spearman_brown(main$icc, 7) > 0.9)

sh <- read_table("split_half.csv")
expect(sprintf("%s (95\\%% CI %s to %s)", f2(sh$observed), f2(sh$lo), f2(sh$hi)), comma(sh$participants),
       sprintf("against %s predicted from the intraclass correlation of the same days", f2(sh$predicted)),
       sprintf("a difference of $-%s$ (95\\%% CI $-%s$ to $-%s$)", f2(-sh$gap), f2(-sh$gap_lo), f2(-sh$gap_hi)),
       sprintf("or %d and %d days at the lower end", main$days_for_0.8_at_lo, main$days_for_0.9_at_lo))
stopifnot(sh$gap_hi < 0, sh$lo > 0.8)
sr <- read_table("split_half_random.csv")
expect(sprintf("the correlation was %s (middle 95\\%% of splits %s to %s) against %s predicted", f2(sr$observed), f2(sr$lo), f2(sr$hi), f2(sr$predicted)),
       sprintf("A split-half check in date order gave %s against %s predicted", f2(sh$observed), f2(sh$predicted)))
stopifnot(abs(sr$observed - sr$predicted) < 0.01)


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
               pct(r("person")$share_without_rhythm), pct(r("day")$share_without_rhythm), pct(r("hour")$share_without_rhythm)))


## 4. Step 3 -------------------------------------------------------------------
ms <- read_table("mfpca_sample.csv")
expect(comma(ms$days), pct(ms$share_of_valid_days, 1), comma(ms$participants))

lv <- read_table("mfpca_levels.csv")
l <- function(comp) lv[component == comp]
expect(pci(l("participant")$share, l("participant")$lo, l("participant")$hi), pci(l("day")$share, l("day")$lo, l("day")$hi),
       pci(l("within_day")$share, l("within_day")$lo, l("within_day")$hi),
       sprintf("put %s between participants, %s at the day level and %s within days",
               pct(l("participant")$share), pct(l("day")$share), pct(l("within_day")$share)),
       sprintf("against %s)", pct(l("participant")$share)), sprintf("(%s of the variance around the shared rhythm)", pct(l("within_day")$share)),
       sprintf("the day level (%s) came from", pct(l("day")$share)))

res <- read_table("resolution.csv")
expect(sprintf("%s minutes (main) & %.3f & %.3f & %.3f", 60, res[1]$participant, res[1]$day, res[1]$within_day),
       sprintf("30 minutes & %.3f & %.3f & %.3f", res[2]$participant, res[2]$day, res[2]$within_day),
       sprintf("the participant share fell to %s, the day-level share was %s and the within-day share rose to %s",
               pct(res[2]$participant), pct(res[2]$day), pct(res[2]$within_day)),
       sprintf("%s for hours and %s for half-hours", pct(res[1]$participant), pct(res[2]$participant)))
stopifnot(res[2]$participant < res[1]$participant)

ds <- read_table("day_structure.csv")
lags <- read_table("day_lag_correlation.csv")
pc <- read_table("day_pair_correlation.csv")
g <- function(x) pc[group == x, correlation]
expect(sprintf("Two weekdays of the same participant correlated at %s, but a weekday and a weekend day only at %s",
               f2(g("weekday and weekday")), f2(g("weekday and weekend"))),
       sprintf("from %s for adjacent valid days to %s for days five valid days apart", f2(g("lag 1")), f2(g("lag 5"))),
       sprintf("the covariance of the participant deviations was %s of their variance", f2(ds$value[1])),
       sprintf("the same ratio was %s", f2(ds$value[2])),
       sprintf("correlated at %s between hours one hour apart, %s two hours apart and %s four hours apart",
               f2(lags$correlation[1]), f2(lags$correlation[2]), f2(lags$correlation[4])))
stopifnot(abs(lags$correlation[5:6]) < 0.03, ds$value[2] < ds$value[1])

dd <- read_table("day_distance.csv")
signed <- function(x) sprintf("$%s$\\%%", sprintf("%.1f", 100 * x))
expect(sprintf("%s between hours 1 to 3 hours apart, %s between hours 4 to 6 hours apart and %s (95\\%% CI %s to %s) between hours 7 or more hours apart",
               signed(dd$share[1]), signed(dd$share[2]), signed(dd$share[3]), signed(dd$lo[3]), signed(dd$hi[3])))
stopifnot(dd$share[1] > dd$share[2], dd$share[2] > dd$share[3], abs(dd$share[3]) < 0.01)

bh <- read_table("mfpca_by_hour.csv")
sp <- read_table("split_half_by_hour.csv")
range_days <- function(hours) range(bh[hour %in% hours, days_for_0.8])
expect(sprintf("ranged from %s at %02d:00 to %s at %02d:00", f2(min(bh$reliability)), bh[which.min(reliability), hour],
               f2(max(bh$reliability)), bh[which.max(reliability), hour]),
       sprintf("%d to %d days are needed between 06:00 and 10:00, %d to %d in the afternoon and %d to %d between 00:00 and 05:00",
               range_days(6:9)[1], range_days(6:9)[2], range_days(12:17)[1], range_days(12:17)[2], range_days(0:4)[1], range_days(0:4)[2]),
       sprintf("up to %d at night", range_days(0:4)[2]),
       sprintf("reliability of %s to %s, so %d to %d days are needed in the morning and up to %d at night",
               f2(min(bh$reliability)), f2(max(bh$reliability)), range_days(6:9)[1], range_days(6:9)[2], range_days(0:4)[2]),
       sprintf("needs %d to %d days", range_days(6:9)[1], range_days(0:4)[2]))
step2 <- r("person")$share_without_rhythm
expect(sprintf("implies the same one-day reliability, %s, at every hour", f2(step2)),
       sprintf("implied %s to %s", f2(min(sp$one_day)), f2(max(sp$one_day))),
       sprintf("(one-day reliability %s to %s against %s)", f2(min(sp$one_day)), f2(max(sp$one_day)), f2(step2)),
       sprintf("On the log scale the daily value is %s", f2(icc[2]$icc)))
stopifnot(min(sp$one_day) > step2, all(bh$reliability < icc[2]$icc),
          all(sp$days_for_0.8 - bh$days_for_0.8 >= 0), all(sp$days_for_0.8 - bh$days_for_0.8 <= 2),
          all(bh[!hour %in% 5:9, days_for_0.8] > 7), all(bh$reliability < icc[1]$icc))

shapes <- unique(read_table("mfpca_shapes.csv")[, .(level, pc, fve)])
expect(sprintf("(%s of the participant variance)", pct(shapes[level == "person" & pc == 1, fve])),
       sprintf("The second (%s)", pct(shapes[level == "person" & pc == 2, fve])),
       sprintf("the first component (%s)", pct(shapes[level == "day" & pc == 1, fve])),
       sprintf("the second (%s)", pct(shapes[level == "day" & pc == 2, fve])),
       sprintf("explain only %s of the day-to-day variance", pct(sum(shapes[level == "day", fve]))))

pooled <- read_table("pooled_fpca.csv")
expect(pct(pooled$value[1], 1), sprintf("first participant component was %s", f2(pooled$value[2])),
       sprintf("first day component %s", f2(pooled$value[3])))


## 5. Sensitivity --------------------------------------------------------------
sens <- read_table("sensitivity.csv")
labels <- c("Main analysis", "Other valid-day rule", "At least 4 valid days", "2011--2012 only", "2013--2014 only",
            "Aged 20--39", "Aged 40--59", "Aged 60 and older")
for (r in seq_len(nrow(sens))) {
  expect(sprintf("%s & %s & %.3f & %.3f & %.3f", labels[r], comma(sens$participants[r]), sens$icc_daily[r],
                 sens$person[r], sens$moment_person[r]))
}
expect(sprintf("%s participants with %s days", comma(sens$participants[2]), comma(sens$days[2])),
       sprintf("the intraclass correlation ranged from %.3f to %.3f and the step 3 participant share from %.3f to %.3f",
               min(sens$icc_daily[2:5]), max(sens$icc_daily[2:5]), min(sens$moment_person[2:5]), max(sens$moment_person[2:5])),
       sprintf("only about a third of the rest (%s)", pct(sens$moment_person[1])))
main_row <- sens[sample == "main analysis"]
four <- sens[sample == "at least 4 valid days"]
stopifnot(all(abs(unlist(four[, .(icc_daily, person, day, hour, moment_person, moment_day)]) -
                  unlist(main_row[, .(icc_daily, person, day, hour, moment_person, moment_day)])) < 0.01),
          all(sens$days_for_0.8[1:5] == 3))

ag <- read_table("age_groups.csv")
a <- function(q) ag[quantity == q]
ci <- function(q) sprintf("%s (%s to %s)", f2(a(q)$estimate), f2(a(q)$lo), f2(a(q)$hi))
s_age <- function(x) sens[sample == x]
expect(sprintf("%s (95\\%% CI %s to %s) in adults aged 20 to 39", f2(a("daily ICC, 20-39")$estimate), f2(a("daily ICC, 20-39")$lo), f2(a("daily ICC, 20-39")$hi)),
       sprintf("%s in those aged 40 to 59, and %s", f2(s_age("aged 40-59")$icc_daily), ci("daily ICC, 60 and older")),
       sprintf("a difference of %s", ci("daily ICC, older minus younger")),
       sprintf("needs %d days in the youngest group and %d to %d in the oldest", s_age("aged 20-39")$days_for_0.8,
               days_needed(a("daily ICC, 60 and older")$hi, 0.8), days_needed(a("daily ICC, 60 and older")$lo, 0.8)),
       sprintf("from %s to %s and %s, a difference of %s", f2(s_age("aged 20-39")$moment_person), f2(s_age("aged 40-59")$moment_person),
               f2(s_age("aged 60 and older")$moment_person), ci("hourly participant share, older minus younger")),
       sprintf("from %s for daily totals in adults aged 20 to 39 to %s in those aged 60 or older",
               f2(s_age("aged 20-39")$icc_daily), f2(s_age("aged 60 and older")$icc_daily)),
       sprintf("two to three for adults aged 60 or older and four for those aged 20 to 39"))
young <- s_age("aged 20-39")
old   <- s_age("aged 60 and older")
sd_day    <- function(s) 1000 * sqrt(s$var_day)
sd_person <- function(s) 1000 * sqrt(s$var_person)
expect(sprintf("was %s steps against %s in the youngest", comma(sd_day(old)), comma(sd_day(young))),
       sprintf("%s against %s steps per day", comma(old$mean_steps), comma(young$mean_steps)),
       sprintf("day-to-day variation was %s against %s, and the variation between participants was %s against %s",
               f2(sd_day(old) / old$mean_steps), f2(sd_day(young) / young$mean_steps),
               f2(sd_person(old) / old$mean_steps), f2(sd_person(young) / young$mean_steps)),
       sprintf("the variance between participants was %s against %s and the variance between days %s against %s",
               f2(old$log_var_person), f2(young$log_var_person), f2(old$log_var_day), f2(young$log_var_day)))
stopifnot(days_needed(a("daily ICC, 20-39")$lo, 0.8) == 4, days_needed(a("daily ICC, 20-39")$hi, 0.8) == 4,
          old$log_var_person > 3 * young$log_var_person, abs(old$log_var_day / young$log_var_day - 1) < 0.2,
          s_age("aged 60 and older")$days_for_0.8 == 2, s_age("aged 20-39")$days_for_0.8 == 4, a("daily ICC, older minus younger")$lo > 0,
          a("hourly participant share, older minus younger")$lo > 0, all(diff(sens[6:8, icc_daily]) > 0))


## 6. Report -------------------------------------------------------------------
cat("numbers found in the article:", length(found), "\n")
if (length(missing) > 0) {
  cat("NOT found in the article:\n")
  writeLines(paste(" ", missing))
}
stopifnot(length(missing) == 0)
