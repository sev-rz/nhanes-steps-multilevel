# The three models of the analysis. Scripts 02 to 05 call them on the main sample and on the sensitivity samples.

library(lme4)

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

# Day-by-bin matrix of log(1 + steps per bin) for days with every bin observed, centred by the mean weekday
# or weekend profile so that step 3 sees the same residuals as step 2.
profile_matrix <- function(h, bin = "hour") {
  wide <- dcast(h, as.formula(paste("SEQN + day + weekend ~", bin)), value.var = "y")
  wide <- wide[complete.cases(wide)]
  Y <- as.matrix(wide[, !c("SEQN", "day", "weekend")])
  for (w in c(FALSE, TRUE)) {
    rows <- wide$weekend == w
    Y[rows, ] <- sweep(Y[rows, , drop = FALSE], 2, colMeans(Y[rows, , drop = FALSE]))
  }
  list(Y = Y, id = wide$SEQN)
}

# Participant covariance C_b (Di et al. 2009): the mean product Y_ij Y_ik' over pairs of two different days j != k
# of the same participant. For one participant with day sum s, the sum over all such pairs is s s' - sum_j Y_ij Y_ij',
# so no loop over pairs is needed. Each participant with at least 2 days gets the same weight.
pair_covariance <- function(Y, id) {
  s <- rowsum(Y, id)
  n <- as.vector(rowsum(rep(1, length(id)), id))
  w <- ifelse(n >= 2, 1 / (n * (n - 1)), 0) / sum(n >= 2)
  w_day <- w[match(id, as.numeric(rownames(s)))]
  crossprod(s * sqrt(w)) - crossprod(Y * sqrt(w_day))
}

# Step 3: multilevel FPCA by the method of moments, without smoothing (study guide 5.5; Di et al. 2009).
# Products from the same day estimate C_T, products from two different days of the same participant estimate
# C_b, and C_e = C_T - C_b holds the day-to-day variation. The part of C_e shared by two different hours is the
# day level (it would be a shift of the whole day if it did not depend on how far apart the hours are); the rest
# varies from hour to hour within the day.
moment_mfpca <- function(p) {
  C_T <- crossprod(p$Y) / nrow(p$Y)
  C_b <- pair_covariance(p$Y, p$id)
  C_e <- C_T - C_b
  shared <- function(C) mean(C[row(C) != col(C)])
  shares <- c(participant = mean(diag(C_b)), day = shared(C_e), within_day = mean(diag(C_e)) - shared(C_e)) /
    mean(diag(C_T))
  list(C_T = C_T, C_b = C_b, C_e = C_e, shares = shares)
}

participant_share <- function(p) moment_mfpca(p)$shares[["participant"]]
