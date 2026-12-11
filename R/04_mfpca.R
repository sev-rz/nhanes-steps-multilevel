# Step 3: multilevel FPCA of the 24-hour step profile. How large are the participant and day levels
# at each hour, and what shapes do participants and days differ by?

## 0. Configuration ------------------------------------------------------------
source("R/common.R")
source("R/models.R")

N_SHAPES    <- 3          # eigenfunctions shown at each level
KNOTS_CHECK <- c(8, 12, 16)


## 1. Data ---------------------------------------------------------------------
hh <- read_data("hours_main")
p  <- profile_matrix(hh)
mfpca_sample <- data.table(days = nrow(p$Y), participants = uniqueN(p$id),
                           share_of_valid_days = nrow(p$Y) / uniqueN(hh[, .(SEQN, day)]))
print(mfpca_sample)
save_table(mfpca_sample, "mfpca_sample.csv")


## 2. Multilevel FPCA ----------------------------------------------------------
f <- fit_mfpca(p)
by_hour <- data.table(hour = 0:23, observed = apply(p$Y, 2, var),
                      person = f$person_t, day = f$day_t, noise = f$noise)
by_hour[, person_share := person / (person + day + noise)]
by_hour[, icc := person / (person + day)]
by_hour[, days_for_0.8 := days_needed(person_share, 0.8)]   # days to average for one hour of the day

# Without smoothing: products of residuals from two different days of the same participant estimate the
# participant covariance K_B (Di et al. 2009). Each participant with at least 2 days counts once.
pair_covariance <- function(Y, id) {
  s <- rowsum(Y, id)
  n <- as.vector(rowsum(rep(1, length(id)), id))
  w <- ifelse(n >= 2, 1 / (n * (n - 1)), 0) / sum(n >= 2)
  w_day <- w[match(id, as.numeric(rownames(s)))]
  crossprod(s * sqrt(w)) - crossprod(Y * sqrt(w_day))
}
K_B_raw <- pair_covariance(p$Y, p$id)
by_hour[, person_unsmoothed := diag(K_B_raw)]
# Reliability of one day's value at each hour without smoothing or a constant noise variance:
# the raw participant variance over the observed variance at that hour.
by_hour[, reliability_raw := person_unsmoothed / observed]
by_hour[, days_raw := days_needed(reliability_raw, 0.8)]

level_sum <- function(fit) c(person = mean(fit$person_t), day = mean(fit$day_t), noise = fit$noise)


## 3. Bootstrap over participants ----------------------------------------------
boot <- parallel::mclapply(seq_len(N_BOOT), function(b) {
  set.seed(SEED + b)
  draw <- resample_ids(p$id)
  rows <- split(seq_along(p$id), p$id)[as.character(draw)]
  q <- list(Y = p$Y[unlist(rows), ], id = rep(seq_along(draw), lengths(rows)),
            visit = unlist(lapply(rows, seq_along)))
  fb <- fit_mfpca(q)
  list(levels = level_sum(fb), rho_w = fb$rho_w, icc_t = fb$person_t / (fb$person_t + fb$day_t))
}, mc.cores = N_CORES)
stopifnot(length(boot) == N_BOOT, !any(sapply(boot, inherits, "try-error")))

boot_levels <- t(sapply(boot, function(b) b$levels / sum(b$levels)))
boot_icc_t  <- t(sapply(boot, `[[`, "icc_t"))
by_hour[, icc_lo := apply(boot_icc_t, 2, quantile, 0.025)]
by_hour[, icc_hi := apply(boot_icc_t, 2, quantile, 0.975)]
print_rounded(by_hour)
save_table(by_hour, "mfpca_by_hour.csv")

est <- level_sum(f)
levels <- data.table(component = names(est), variance = est, share = est / sum(est),
                     lo = apply(boot_levels, 2, quantile, 0.025), hi = apply(boot_levels, 2, quantile, 0.975))
levels <- rbind(levels, data.table(component = "rho_w (person / (person + day))", variance = NA,
                                   share = f$rho_w,
                                   lo = quantile(sapply(boot, `[[`, "rho_w"), 0.025),
                                   hi = quantile(sapply(boot, `[[`, "rho_w"), 0.975)))
print_rounded(levels)
save_table(levels, "mfpca_levels.csv")


## 4. Shapes at each level -----------------------------------------------------
fve <- function(ev) ev / sum(ev)
shapes <- rbind(
  data.table(level = "person", pc = rep(1:N_SHAPES, each = 24), hour = 0:23,
             value = c(f$fit$efunctions$level1[, 1:N_SHAPES]),
             fve = rep(fve(f$fit$evalues$level1)[1:N_SHAPES], each = 24)),
  data.table(level = "day", pc = rep(1:N_SHAPES, each = 24), hour = 0:23,
             value = c(f$fit$efunctions$level2[, 1:N_SHAPES]),
             fve = rep(fve(f$fit$evalues$level2)[1:N_SHAPES], each = 24)))
save_table(shapes, "mfpca_shapes.csv")
print(unique(shapes[, .(level, pc, fve = round(fve, 3))]))


## 5. Baseline: ordinary FPCA of all days pooled -------------------------------
pooled <- prcomp(p$Y, center = TRUE)
cosine <- function(a, b) abs(sum(a * b)) / sqrt(sum(a^2) * sum(b^2))
pooled_pca <- data.table(
  quantity = c("pooled PC1 share of variance", "|cos| pooled PC1 vs person PC1", "|cos| pooled PC1 vs day PC1",
               "pooled PC2 share of variance", "|cos| pooled PC2 vs person PC2", "|cos| pooled PC2 vs day PC2"),
  value = c(fve(pooled$sdev^2)[1], cosine(pooled$rotation[, 1], f$fit$efunctions$level1[, 1]),
            cosine(pooled$rotation[, 1], f$fit$efunctions$level2[, 1]),
            fve(pooled$sdev^2)[2], cosine(pooled$rotation[, 2], f$fit$efunctions$level1[, 2]),
            cosine(pooled$rotation[, 2], f$fit$efunctions$level2[, 2])))
print_rounded(pooled_pca)
save_table(pooled_pca, "pooled_fpca.csv")
save_table(data.table(hour = 0:23, pc1 = pooled$rotation[, 1], pc2 = pooled$rotation[, 2]), "pooled_shapes.csv")


## 6. Sensitivity to the smoothing --------------------------------------------
# With 24 points per day, the split between smooth day-level variation and hour-level noise depends on
# how much the covariances are smoothed; the participant level does not.
knots <- rbindlist(lapply(KNOTS_CHECK, function(k) {
  fk <- if (k == MFPCA_KNOTS) f else fit_mfpca(p, knots = k)
  lv <- level_sum(fk)
  data.table(knots = k, person = lv[["person"]] / sum(lv), day = lv[["day"]] / sum(lv),
             noise = lv[["noise"]] / sum(lv), noise_variance = lv[["noise"]], rho_w = fk$rho_w)
}))
print_rounded(knots)
save_table(knots, "mfpca_knots.csv")


## 7. Day-to-day variation without a model -------------------------------------
# Deviations of each complete day from the participant's mean profile estimate the day-level covariance
# plus the noise on its diagonal.
n_days <- as.vector(table(p$id)[as.character(p$id)])
keep <- n_days >= 2
means <- rowsum(p$Y[keep, ], p$id[keep]) / as.vector(table(p$id[keep]))
deviation <- p$Y[keep, ] - means[as.character(p$id[keep]), ]
C_within <- crossprod(deviation) / (sum(keep) - uniqueN(p$id[keep]))

lag_mean   <- function(C, k) mean(C[cbind(1:(24 - k), (1 + k):24)])
off_vs_var <- function(C) mean(C[row(C) != col(C)]) / mean(diag(C))   # 1 for a pure whole-day shift, 0 for noise

day_lags <- data.table(lag_hours = 1:6, correlation = sapply(1:6, function(k) lag_mean(cov2cor(C_within), k)))
day_structure <- data.table(
  quantity = c("participant share without smoothing", "covariance between hours over variance, participant deviations",
               "covariance between hours over variance, day deviations"),
  value = c(mean(by_hour$person_unsmoothed) / mean(by_hour$observed), off_vs_var(K_B_raw), off_vs_var(C_within)))
print_rounded(day_lags)
print_rounded(day_structure)
save_table(day_lags, "day_lag_correlation.csv")
save_table(day_structure, "day_structure.csv")


## 8. Validation by hour: the first 3 valid days against the next 3 -------------
hh[, r := y - mean(y), by = .(hour, weekend)]
setorder(hh, SEQN, hour, day)
hh[, order := seq_len(.N), by = .(SEQN, hour)]
hh[, n_hour := .N, by = .(SEQN, hour)]
split_hour <- hh[n_hour >= 6 & order <= 6, .(first = mean(r[order <= 3]), second = mean(r[order > 3])), by = .(SEQN, hour)][
  , .(participants = .N, observed = cor(first, second)), by = hour][order(hour)]
split_hour[, predicted := spearman_brown(by_hour$person_share, 3)]
split_hour[, one_day := observed / (3 - 2 * observed)]   # Spearman-Brown solved for one day
split_hour[, days_for_0.8 := days_needed(one_day, 0.8)]
split_hour[, days_raw := by_hour$days_raw]
print_rounded(split_hour)
save_table(split_hour, "split_half_by_hour.csv")
