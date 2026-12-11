# The three models of the analysis. Scripts 02 to 05 call them on the main sample and on the sensitivity samples.

library(lme4)
library(refund)

MFPCA_KNOTS <- 12   # FACE needs fewer knots than the 24 hourly points; 04_mfpca.R checks 6, 8 and 16


# Step 1: random intercept for the participant on daily total steps (thousands).
fit_daily <- function(d, y = "steps_k") {
  m <- lmer(reformulate(c("weekend", "(1 | SEQN)"), y), data = d)
  v_person <- as.numeric(VarCorr(m)$SEQN)
  c(icc = v_person / (v_person + sigma(m)^2), var_person = v_person, var_day = sigma(m)^2,
    weekend = unname(fixef(m)["weekendTRUE"]))
}

# Step 2: participant and day random intercepts on log(1 + steps per hour), with a shared
# hourly rhythm for weekdays and for weekend days as fixed effects.
fit_three_level <- function(h) {
  m <- lmer(y ~ factor(hour) * weekend + (1 | SEQN) + (1 | SEQN:day), data = h)
  vc <- as.data.frame(VarCorr(m))
  c(person = vc$vcov[vc$grp == "SEQN"], day = vc$vcov[vc$grp == "SEQN:day"],
    hour = sigma(m)^2, rhythm = var(predict(m, re.form = NA)))
}

# Hour-by-day matrix of log(1 + steps per hour) for days with all 24 hours, centred by the
# mean weekday or weekend profile so that the MFPCA sees the same residuals as step 2.
profile_matrix <- function(h) {
  wide <- dcast(h, SEQN + day + weekend ~ hour, value.var = "y")
  wide <- wide[complete.cases(wide)]
  Y <- as.matrix(wide[, as.character(0:23), with = FALSE])
  for (w in c(FALSE, TRUE)) {
    rows <- wide$weekend == w
    Y[rows, ] <- sweep(Y[rows, , drop = FALSE], 2, colMeans(Y[rows, , drop = FALSE]))
  }
  list(Y = Y, id = wide$SEQN, visit = wide[, seq_len(.N), by = SEQN]$V1)
}

# Step 3: multilevel FPCA (Di et al. 2009) by the fast method of Cui et al. (2023).
fit_mfpca <- function(p, knots = MFPCA_KNOTS) {
  f <- mfpca.face(p$Y, id = p$id, visit = p$visit, twoway = FALSE, knots = knots, pve = 0.99)
  person_t <- drop(f$efunctions$level1^2 %*% f$evalues$level1)
  day_t    <- drop(f$efunctions$level2^2 %*% f$evalues$level2)
  list(fit = f, person_t = person_t, day_t = day_t, noise = f$sigma2,
       rho_w = sum(f$evalues$level1) / (sum(f$evalues$level1) + sum(f$evalues$level2)))
}


# Without smoothing: products of residuals from two different days of the same participant estimate the
# participant covariance K_B (Di et al. 2009). Each participant with at least 2 days counts once.
pair_covariance <- function(Y, id) {
  s <- rowsum(Y, id)
  n <- as.vector(rowsum(rep(1, length(id)), id))
  w <- ifelse(n >= 2, 1 / (n * (n - 1)), 0) / sum(n >= 2)
  w_day <- w[match(id, as.numeric(rownames(s)))]
  crossprod(s * sqrt(w)) - crossprod(Y * sqrt(w_day))
}

# Participant share of the variance around the rhythm, without smoothing.
raw_participant_share <- function(p) mean(diag(pair_covariance(p$Y, p$id))) / mean(apply(p$Y, 2, var))
