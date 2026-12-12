# Do the three answers change with the valid-day rule or between the two survey cycles?

## 0. Configuration ------------------------------------------------------------
source("R/common.R")
source("R/models.R")


summarise_sample <- function(d) {
  d <- copy(d)
  d[, steps_k := steps / 1000]
  d[, log_steps := log1p(steps)]
  h <- hours[d[, .(SEQN, day)], on = .(SEQN, day), nomatch = NULL]
  h[, y := log1p(steps)]
  daily <- fit_daily(d)
  daily_log <- fit_daily(d, "log_steps")
  v <- fit_three_level(h)
  residual <- v[c("person", "day", "hour")] / sum(v[c("person", "day", "hour")])
  m <- moment_mfpca(profile_matrix(h))
  data.table(participants = uniqueN(d$SEQN), days = nrow(d),
             icc_daily = daily["icc"], days_for_0.8 = days_needed(daily["icc"], 0.8),
             rhythm = v["rhythm"] / sum(v), person = residual["person"], day = residual["day"],
             hour = residual["hour"], moment_person = m$shares[["participant"]], moment_day = m$shares[["day"]],
             moment_within = m$shares[["within_day"]], mean_steps = mean(d$steps),
             var_person = daily[["var_person"]], var_day = daily[["var_day"]],
             log_var_person = daily_log[["var_person"]], log_var_day = daily_log[["var_day"]])
}

hours_of <- function(d) {
  h <- hours[d[, .(SEQN, day)], on = .(SEQN, day), nomatch = NULL]
  h[, y := log1p(steps)]
  h
}

# Daily ICC and hourly participant share (step 3) of a resample of participants. The day table and the
# hour table are resampled with the same draw, so a participant keeps the same new id in both.
two_shares <- function(d, h, draw) {
  d <- stack_resample(d, draw)
  d[, steps_k := steps / 1000]
  c(icc = unname(fit_daily(d)["icc"]), hourly = participant_share(profile_matrix(stack_resample(h, draw))))
}


## 1. Data ---------------------------------------------------------------------
days  <- read_data("days")
hours <- read_data("hours")
samples <- list(
  "main analysis"                 = select_days(days, days$main_rule),
  "other valid-day rule"           = select_days(days, days$koffman_rule),
  "at least 4 valid days"         = select_days(days, days$main_rule, min_days = 4),
  "2011-2012 cycle only"          = select_days(days, days$main_rule & days$cycle == 7),
  "2013-2014 cycle only"          = select_days(days, days$main_rule & days$cycle == 8),
  "aged 20-39"                    = select_days(days, days$main_rule & days$age <= 39),
  "aged 40-59"                    = select_days(days, days$main_rule & days$age >= 40 & days$age <= 59),
  "aged 60 and older"             = select_days(days, days$main_rule & days$age >= 60))


## 2. The three steps on each sample -------------------------------------------
sensitivity <- rbindlist(lapply(names(samples), function(name) {
  cat("sample:", name, "\n")
  cbind(sample = name, summarise_sample(samples[[name]]))
}))
print_rounded(sensitivity)
save_table(sensitivity, "sensitivity.csv")


## 3. Age groups: bootstrap over participants within each group -----------------
young <- samples[["aged 20-39"]]
old   <- samples[["aged 60 and older"]]
h_young <- hours_of(young)
h_old   <- hours_of(old)
boot <- do.call(rbind, parallel::mclapply(seq_len(N_BOOT), function(b) {
  set.seed(SEED + b)
  c(two_shares(young, h_young, resample_ids(young$SEQN)), two_shares(old, h_old, resample_ids(old$SEQN)))
}, mc.cores = N_CORES))
stopifnot(nrow(boot) == N_BOOT)
colnames(boot) <- c("icc_young", "hourly_young", "icc_old", "hourly_old")
boot <- cbind(boot, icc_diff = boot[, "icc_old"] - boot[, "icc_young"],
              hourly_diff = boot[, "hourly_old"] - boot[, "hourly_young"])
est_young <- unlist(sensitivity[sample == "aged 20-39", .(icc_daily, moment_person)])
est_old   <- unlist(sensitivity[sample == "aged 60 and older", .(icc_daily, moment_person)])
ci <- apply(boot[, c("icc_young", "icc_old", "icc_diff", "hourly_young", "hourly_old", "hourly_diff")], 2,
            quantile, c(0.025, 0.975))
age_groups <- data.table(
  quantity = c("daily ICC, 20-39", "daily ICC, 60 and older", "daily ICC, older minus younger",
               "hourly participant share, 20-39", "hourly participant share, 60 and older",
               "hourly participant share, older minus younger"),
  estimate = c(est_young[1], est_old[1], est_old[1] - est_young[1],
               est_young[2], est_old[2], est_old[2] - est_young[2]),
  lo = ci[1, ], hi = ci[2, ])
print_rounded(age_groups)
save_table(age_groups, "age_groups.csv")
