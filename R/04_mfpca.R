# Step 3: multilevel FPCA of the 24-hour step profile by the method of moments, as in the study guide (5.5).
# How is the variance split between participants, days and hours within a day, and at which hours does
# one day measure a participant well?

## 0. Configuration ------------------------------------------------------------
source("R/common.R")
source("R/models.R")

N_SHAPES <- 3   # eigenvectors shown at each level
DISTANCES <- list("1 to 3" = 1:3, "4 to 6" = 4:6, "7 to 23" = 7:23)   # hours apart

# Mean covariance of the day-to-day variation between hours a given distance apart, over the mean total variance.
# A shift of the whole day adds the same covariance at every distance; short bouts add it only between nearby hours.
distance_shares <- function(m) {
  apart <- abs(row(m$C_e) - col(m$C_e))
  sapply(DISTANCES, function(k) mean(m$C_e[apart %in% k])) / mean(diag(m$C_T))
}


## 1. Data ---------------------------------------------------------------------
hh <- read_data("hours_main")
p  <- profile_matrix(hh)
mfpca_sample <- data.table(days = nrow(p$Y), participants = uniqueN(p$id),
                           share_of_valid_days = nrow(p$Y) / uniqueN(hh[, .(SEQN, day)]))
print(mfpca_sample)
save_table(mfpca_sample, "mfpca_sample.csv")


## 2. Moment decomposition with a bootstrap over participants ------------------
m <- moment_mfpca(p)
by_hour <- data.table(hour = 0:23, observed = diag(m$C_T), person = diag(m$C_b), within_person = diag(m$C_e))
by_hour[, reliability := person / observed]                   # reliability of one day at this hour
by_hour[, days_for_0.8 := days_needed(reliability, 0.8)]

boot <- parallel::mclapply(seq_len(N_BOOT), function(b) {
  set.seed(SEED + b)
  draw <- resample_ids(p$id)
  rows <- split(seq_along(p$id), p$id)[as.character(draw)]
  mb <- moment_mfpca(list(Y = p$Y[unlist(rows), ], id = rep(seq_along(draw), lengths(rows))))
  list(shares = mb$shares, reliability = diag(mb$C_b) / diag(mb$C_T), distance = distance_shares(mb))
}, mc.cores = N_CORES)
stopifnot(length(boot) == N_BOOT, !any(sapply(boot, inherits, "try-error")))

boot_shares <- t(sapply(boot, `[[`, "shares"))
levels <- data.table(component = names(m$shares), share = m$shares,
                     lo = apply(boot_shares, 2, quantile, 0.025), hi = apply(boot_shares, 2, quantile, 0.975))
print_rounded(levels)
save_table(levels, "mfpca_levels.csv")

boot_rel <- t(sapply(boot, `[[`, "reliability"))
by_hour[, reliability_lo := apply(boot_rel, 2, quantile, 0.025)]
by_hour[, reliability_hi := apply(boot_rel, 2, quantile, 0.975)]
print_rounded(by_hour)
save_table(by_hour, "mfpca_by_hour.csv")

boot_distance <- t(sapply(boot, `[[`, "distance"))
day_distance <- data.table(hours_apart = names(DISTANCES), share = distance_shares(m),
                           lo = apply(boot_distance, 2, quantile, 0.025), hi = apply(boot_distance, 2, quantile, 0.975))
print_rounded(day_distance)
save_table(day_distance, "day_distance.csv")


## 3. Shapes at each level -----------------------------------------------------
# Eigenvectors of C_b and C_e; negative eigenvalues of the moment estimates are dropped.
eigen_positive <- function(C) {
  e <- eigen(C, symmetric = TRUE)
  keep <- e$values > 0
  list(values = e$values[keep], vectors = e$vectors[, keep])
}
e_b <- eigen_positive(m$C_b)
e_e <- eigen_positive(m$C_e)
shape_table <- function(e, level) {
  data.table(level = level, pc = rep(1:N_SHAPES, each = 24), hour = 0:23,
             value = c(e$vectors[, 1:N_SHAPES]), fve = rep((e$values / sum(e$values))[1:N_SHAPES], each = 24))
}
shapes <- rbind(shape_table(e_b, "person"), shape_table(e_e, "day"))
save_table(shapes, "mfpca_shapes.csv")
print(unique(shapes[, .(level, pc, fve = round(fve, 3))]))


## 4. Baseline: ordinary FPCA of all days pooled -------------------------------
pooled <- prcomp(p$Y, center = TRUE)
fve <- function(ev) ev / sum(ev)
cosine <- function(a, b) abs(sum(a * b)) / sqrt(sum(a^2) * sum(b^2))
pooled_pca <- data.table(
  quantity = c("pooled PC1 share of variance", "|cos| pooled PC1 vs person PC1", "|cos| pooled PC1 vs day PC1"),
  value = c(fve(pooled$sdev^2)[1], cosine(pooled$rotation[, 1], e_b$vectors[, 1]),
            cosine(pooled$rotation[, 1], e_e$vectors[, 1])))
print_rounded(pooled_pca)
save_table(pooled_pca, "pooled_fpca.csv")
save_table(data.table(hour = 0:23, pc1 = pooled$rotation[, 1]), "pooled_shapes.csv")


## 5. How day-to-day variation is shaped ---------------------------------------
# Correlation of the day-to-day variation between hours k apart, and the covariance shared by two different
# hours relative to the variance (1 for a shift of all 24 hours, 0 for variation that is specific to each hour).
lag_mean   <- function(C, k) mean(C[cbind(1:(24 - k), (1 + k):24)])
off_vs_var <- function(C) mean(C[row(C) != col(C)]) / mean(diag(C))
day_lags <- data.table(lag_hours = 1:6, correlation = sapply(1:6, function(k) lag_mean(cov2cor(m$C_e), k)))
day_structure <- data.table(
  quantity = c("covariance between hours over variance, participant", "covariance between hours over variance, day"),
  value = c(off_vs_var(m$C_b), off_vs_var(m$C_e)))
print_rounded(day_lags)
print_rounded(day_structure)
save_table(day_lags, "day_lag_correlation.csv")
save_table(day_structure, "day_structure.csv")


## 6. Sensitivity to the time resolution: half-hour bins ------------------------
half <- read_data("halfhours")[hh[, .(SEQN, day)][, unique(.SD)], on = .(SEQN, day), nomatch = NULL]
half[, y := log1p(steps)]
m30 <- moment_mfpca(profile_matrix(half, bin = "bin"))
resolution <- data.table(bin_minutes = c(60, 30), rbind(m$shares, m30$shares))
print_rounded(resolution)
save_table(resolution, "resolution.csv")


## 7. Validation by hour: the first 3 valid days against the next 3 -------------
hh[, r := y - mean(y), by = .(hour, weekend)]
setorder(hh, SEQN, hour, day)
hh[, day_index := seq_len(.N), by = .(SEQN, hour)]
hh[, n_hour := .N, by = .(SEQN, hour)]
halves <- hh[n_hour >= 6 & day_index <= 6, .(first = mean(r[day_index <= 3]), second = mean(r[day_index > 3])),
             by = .(SEQN, hour)]
split_hour <- halves[, .(participants = .N, observed = cor(first, second)), by = hour][order(hour)]
split_hour[, one_day := observed / (3 - 2 * observed)]   # Spearman-Brown solved for one day
split_hour[, days_for_0.8 := days_needed(one_day, 0.8)]
split_hour[, days_moments := by_hour$days_for_0.8]
print_rounded(split_hour)
save_table(split_hour, "split_half_by_hour.csv")
