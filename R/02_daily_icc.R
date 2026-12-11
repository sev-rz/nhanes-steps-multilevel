# Step 1 (baseline): how well does one day of total steps measure a participant's usual level,
# and how many days are needed?

## 0. Configuration ------------------------------------------------------------
source("R/common.R")
source("R/models.R")

SPLIT_DAYS      <- 3     # the first 3 valid days against the next 3, in date order
N_RANDOM_SPLITS <- 200   # random splits of days for the second version of the check
DAYS_SHOWN <- 1:14


## 1. Data ---------------------------------------------------------------------
days <- read_data("days")
dd <- select_days(days, days$main_rule)
dd[, steps_k := steps / 1000]
dd[, log_steps := log1p(steps)]

people <- dd[, .(age = age[1], female = gender[1] == "Female", cycle = cycle[1], n_valid = n_valid[1],
                 mean_steps = mean(steps)), by = SEQN]
characteristics <- data.table(
  quantity = c("participants", "valid days", "valid days per participant, mean", "participants with 7 valid days",
               "age, mean", "age, SD", "female, %", "2011-2012 cycle, participants", "2013-2014 cycle, participants",
               "steps per valid day, median", "steps per valid day, Q1", "steps per valid day, Q3",
               "weekend days, %"),
  value = c(nrow(people), nrow(dd), mean(people$n_valid), sum(people$n_valid == 7),
            mean(people$age), sd(people$age), 100 * mean(people$female), sum(people$cycle == 7), sum(people$cycle == 8),
            quantile(dd$steps, c(0.5, 0.25, 0.75)), 100 * mean(dd$weekend)))
print_rounded(characteristics, 1)
save_table(characteristics, "characteristics.csv")
valid_days <- dd[, .N, by = .(valid_days = n_valid)][order(valid_days)]
save_table(valid_days[, .(valid_days, days = N, participants = N / valid_days)], "valid_days.csv")

skewness <- function(x) mean(((x - mean(x)) / sd(x))^3)
exploratory <- data.table(
  quantity = c("steps per valid day, mean", "steps per valid day, SD", "steps per valid day, skewness",
               "wake wear hours per valid day, median",
               "participant mean against participant SD of daily steps, correlation"),
  value = c(mean(dd$steps), sd(dd$steps), skewness(dd$steps), median(dd$wake_min / 60),
            people[dd[, .(sd_steps = sd(steps)), by = SEQN], on = "SEQN", cor(mean_steps, sd_steps)]))
print_rounded(exploratory)
save_table(exploratory, "exploratory.csv")
save_table(dd[, .(mean_steps = mean(steps), days = .N), by = weekday][order(weekday)], "steps_by_weekday.csv")

# Who is left out: adults in the step file with fewer than MIN_DAYS valid days.
adults <- days[age >= MIN_AGE, .(age = age[1], female = gender[1] == "Female"), by = SEQN]
adults[, analysed := SEQN %in% dd$SEQN]
selection <- adults[, .(participants = .N, age = mean(age), female = 100 * mean(female)), by = analysed]
selection <- selection[order(-analysed)]
print_rounded(selection, 1)
save_table(selection, "selection.csv")


## 2. ICC of daily steps with a bootstrap over participants --------------------
# Validation outside the model: in participants with at least 2 * SPLIT_DAYS valid days, the mean of their
# first SPLIT_DAYS valid days against the mean of the next SPLIT_DAYS, in date order. If the order of days does not
# matter, this correlation is the Spearman-Brown value of the ICC fitted to the same days.
# day_index numbers the valid days of a participant: 1 for the first, 2 for the second, and so on.
split_half <- function(d) {
  d <- d[order(SEQN, day)]
  d[, day_index := seq_len(.N), by = SEQN]
  d <- d[n_valid >= 2 * SPLIT_DAYS & day_index <= 2 * SPLIT_DAYS]
  f <- fit_daily(d)
  d[, resid := steps_k - f[["weekend"]] * weekend]
  h <- d[, .(first = mean(resid[day_index <= SPLIT_DAYS]), second = mean(resid[day_index > SPLIT_DAYS])), by = SEQN]
  c(observed = cor(h$first, h$second), predicted = spearman_brown(f[["icc"]], SPLIT_DAYS), participants = nrow(h))
}

est     <- fit_daily(dd)
est_log <- fit_daily(dd, "log_steps")
boot <- do.call(rbind, parallel::mclapply(seq_len(N_BOOT), function(b) {
  set.seed(SEED + b)
  d <- stack_resample(dd, resample_ids(dd$SEQN))
  sh <- split_half(d)
  c(icc = unname(fit_daily(d)["icc"]), gap = unname(sh["observed"] - sh["predicted"]))
}, mc.cores = N_CORES))
stopifnot(nrow(boot) == N_BOOT)
icc_ci <- quantile(boot[, "icc"], c(0.025, 0.975))

icc <- data.table(outcome = c("steps per day (thousands)", "log(1 + steps per day)"),
                  icc = c(est["icc"], est_log["icc"]), lo = c(icc_ci[1], NA), hi = c(icc_ci[2], NA),
                  var_person = c(est["var_person"], est_log["var_person"]),
                  var_day = c(est["var_day"], est_log["var_day"]),
                  weekend = c(est["weekend"], est_log["weekend"]))
icc[, days_for_0.8 := days_needed(icc, 0.8)]
icc[, days_for_0.9 := days_needed(icc, 0.9)]
icc[, days_for_0.8_at_lo := days_needed(lo, 0.8)]   # at the lower end of the ICC interval
icc[, days_for_0.9_at_lo := days_needed(lo, 0.9)]
print_rounded(icc)
save_table(icc, "icc.csv")

# Model checks: the random-intercept model assumes normal participant effects and day errors with one variance.
m <- lmer(steps_k ~ weekend + (1 | SEQN), data = dd)
model_checks <- data.table(
  quantity = c("skewness of predicted participant effects", "skewness of day residuals",
               "skewness of predicted participant effects, log scale", "skewness of day residuals, log scale"),
  value = c(skewness(ranef(m)$SEQN[, 1]), skewness(resid(m)),
            skewness(ranef(update(m, log_steps ~ .))$SEQN[, 1]), skewness(resid(update(m, log_steps ~ .)))))
print_rounded(model_checks)
save_table(model_checks, "model_checks.csv")


## 3. Validation: the first 3 valid days against the next 3 --------------------
sh <- split_half(dd)
z    <- atanh(sh[["observed"]])            # Fisher z for the confidence interval of a correlation
z_se <- 1 / sqrt(sh[["participants"]] - 3)
split_check <- data.table(participants = sh[["participants"]], days_each = SPLIT_DAYS, observed = sh[["observed"]],
                          lo = tanh(z - 1.96 * z_se), hi = tanh(z + 1.96 * z_se),
                          predicted = sh[["predicted"]], gap = sh[["observed"]] - sh[["predicted"]],
                          gap_lo = quantile(boot[, "gap"], 0.025), gap_hi = quantile(boot[, "gap"], 0.975))
print_rounded(split_check)
save_table(split_check, "split_half.csv")

# The same check with random splits of days, as in the example project P7: 6 random valid days per
# participant, 3 against 3, repeated; the prediction uses the ICC of all valid days of the same participants.
d6 <- dd[n_valid >= 2 * SPLIT_DAYS]
random_split <- function(b) {
  set.seed(SEED + b)
  d <- copy(d6)[, u := runif(.N)]
  setorder(d, SEQN, u)
  d[, day_index := seq_len(.N), by = SEQN]
  d[, resid := steps_k - est[["weekend"]] * weekend]
  h <- d[day_index <= 2 * SPLIT_DAYS,
         .(first = mean(resid[day_index <= SPLIT_DAYS]), second = mean(resid[day_index > SPLIT_DAYS])), by = SEQN]
  cor(h$first, h$second)
}
draws <- sapply(seq_len(N_RANDOM_SPLITS), random_split)
split_random <- data.table(participants = uniqueN(d6$SEQN), observed = tanh(mean(atanh(draws))),
                           lo = quantile(draws, 0.025), hi = quantile(draws, 0.975),
                           predicted = spearman_brown(fit_daily(d6)[["icc"]], SPLIT_DAYS))
print_rounded(split_random)
save_table(split_random, "split_half_random.csv")

# Why days are not exchangeable: correlation between two of the first 6 valid days of the same participant,
# by their distance in valid-day order and by whether they are weekdays or weekend days.
first6 <- dd[order(SEQN, day)][, day_index := seq_len(.N), by = SEQN]
first6 <- first6[n_valid >= 2 * SPLIT_DAYS & day_index <= 2 * SPLIT_DAYS]
first6[, resid := steps_k - est[["weekend"]] * weekend]
pairs <- first6[first6, on = "SEQN", allow.cartesian = TRUE, nomatch = NULL][day_index < i.day_index]
pairs[, type := fifelse(weekend != i.weekend, "weekday and weekend",
                        fifelse(weekend, "weekend and weekend", "weekday and weekday"))]
pair_cor <- rbind(
  pairs[, .(correlation = cor(resid, i.resid), pairs = .N), by = .(group = paste("lag", i.day_index - day_index))],
  pairs[, .(correlation = cor(resid, i.resid), pairs = .N), by = .(group = type)])
print_rounded(pair_cor)
save_table(pair_cor, "day_pair_correlation.csv")

reliability <- data.table(days = DAYS_SHOWN, reliability = spearman_brown(est["icc"], DAYS_SHOWN),
                          lo = spearman_brown(icc_ci[1], DAYS_SHOWN), hi = spearman_brown(icc_ci[2], DAYS_SHOWN))
save_table(reliability, "reliability_curve.csv")
