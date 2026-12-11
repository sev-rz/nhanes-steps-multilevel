# Do the three answers change with the valid-day rule or between the two survey cycles?

## 0. Configuration ------------------------------------------------------------
source("R/common.R")
source("R/models.R")


summarise_sample <- function(d) {
  d <- copy(d)
  d[, steps_k := steps / 1000]
  h <- hours[d[, .(SEQN, day)], on = .(SEQN, day), nomatch = NULL]
  h[, y := log1p(steps)]
  daily <- fit_daily(d)
  v <- fit_three_level(h)
  residual <- v[c("person", "day", "hour")] / sum(v[c("person", "day", "hour")])
  f <- fit_mfpca(profile_matrix(h))
  lv <- c(mean(f$person_t), mean(f$day_t), f$noise) / sum(mean(f$person_t), mean(f$day_t), f$noise)
  data.table(participants = uniqueN(d$SEQN), days = nrow(d),
             icc_daily = daily["icc"], days_for_0.8 = days_needed(daily["icc"], 0.8),
             rhythm = v["rhythm"] / sum(v), person = residual["person"], day = residual["day"],
             hour = residual["hour"], mfpca_person = lv[1], mfpca_day = lv[2], mfpca_noise = lv[3],
             rho_w = f$rho_w)
}


## 1. Data ---------------------------------------------------------------------
days  <- read_data("days")
hours <- read_data("hours")
samples <- list(
  "main analysis"                 = select_days(days, days$main_rule),
  "other valid-day rule"           = select_days(days, days$koffman_rule),
  "at least 4 valid days"         = select_days(days, days$main_rule, min_days = 4),
  "2011-2012 cycle only"          = select_days(days, days$main_rule & days$cycle == 7),
  "2013-2014 cycle only"          = select_days(days, days$main_rule & days$cycle == 8))


## 2. The three steps on each sample -------------------------------------------
sensitivity <- rbindlist(lapply(names(samples), function(name) {
  cat("sample:", name, "\n")
  cbind(sample = name, summarise_sample(samples[[name]]))
}))
print_rounded(sensitivity)
save_table(sensitivity, "sensitivity.csv")
