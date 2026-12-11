# Step 2: how is the variance of hourly steps split between participants, days and hours within a day?

## 0. Configuration ------------------------------------------------------------
source("R/common.R")
source("R/models.R")

N_BOOT_LMM  <- 100   # one fit takes about 20 s on 1 million hours
CORES_LMM   <- min(N_CORES, 4)   # each fit holds about 1 GB


## 1. Data ---------------------------------------------------------------------
days  <- read_data("days")
hours <- read_data("hours")
main  <- select_days(days, days$main_rule)
hh <- hours[main[, .(SEQN, day)], on = .(SEQN, day), nomatch = NULL]
hh[, y := log1p(steps)]
hour_sample <- data.table(hours = nrow(hh), zero_share = mean(hh$steps == 0),
                          missing_share = 1 - nrow(hh) / (24 * nrow(main)))
print(hour_sample)
save_table(hour_sample, "three_level_sample.csv")
save_data(hh, "hours_main")


## 2. Variance components with a bootstrap over participants -------------------
est <- fit_three_level(hh)
boot <- do.call(rbind, parallel::mclapply(seq_len(N_BOOT_LMM), function(b) {
  set.seed(SEED + b)
  fit_three_level(stack_resample(hh, resample_ids(hh$SEQN)))
}, mc.cores = CORES_LMM))
stopifnot(nrow(boot) == N_BOOT_LMM)

with_rhythm    <- function(v) v / sum(v)
without_rhythm <- function(v) v[c("person", "day", "hour")] / sum(v[c("person", "day", "hour")])
interval <- function(f) apply(t(apply(boot, 1, f)), 2, quantile, c(0.025, 0.975))

parts <- c("person", "day", "hour", "rhythm")
ci_all <- interval(with_rhythm)
ci_res <- interval(without_rhythm)
three_level <- data.table(
  component = parts, variance = est[parts],
  share = with_rhythm(est)[parts], share_lo = ci_all[1, parts], share_hi = ci_all[2, parts],
  share_without_rhythm = c(without_rhythm(est), NA),
  lo_without_rhythm = c(ci_res[1, ], NA), hi_without_rhythm = c(ci_res[2, ], NA))
print_rounded(three_level)
save_table(three_level, "three_level.csv")
