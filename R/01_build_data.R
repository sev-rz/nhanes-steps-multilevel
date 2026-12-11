# Builds the analysis tables from the minute files: one row per day and one row per hour of a day.

## 0. Configuration ------------------------------------------------------------
source("R/common.R")

MIN_COLS <- sprintf("min_%04d", 1:1440)


## 1. Minute matrices aligned on participant and recording day -----------------
steps <- read_minutes("nhanes_1440_adeptsteps.csv.xz")
wear  <- read_minutes("nhanes_1440_PAXPREDM.csv.xz")[steps[, .(SEQN, PAXDAYM)], on = .(SEQN, PAXDAYM)]
flags <- read_minutes("nhanes_1440_PAXQFM.csv.xz")[steps[, .(SEQN, PAXDAYM)], on = .(SEQN, PAXDAYM)]
subj  <- fread(file.path(RAW_DIR, "subject-info.csv"))
stopifnot(!anyNA(wear$PAXDAYWM), identical(wear$PAXDAYWM, steps$PAXDAYWM),
          !anyNA(flags$PAXDAYWM), identical(flags$PAXDAYWM, steps$PAXDAYWM))

S <- as.matrix(steps[, ..MIN_COLS])
W <- as.matrix(wear[, ..MIN_COLS])
Q <- as.matrix(flags[, ..MIN_COLS])
cat("minutes with steps but no wear status:", sum(!is.na(S) & is.na(W)), "\n")

clean <- !is.na(Q) & Q == 0 & !is.na(W)
wake  <- clean & W == 1
worn  <- clean & W != 3          # wake, sleep or unknown, as in Koffman et al.


## 2. Day table ----------------------------------------------------------------
S_worn <- S
S_worn[!worn] <- NA   # day totals sum worn minutes without quality flags, as in Koffman et al.
days <- steps[, .(SEQN, day = PAXDAYM, weekday = PAXDAYWM)]
days[, `:=`(steps = rowSums(S_worn, na.rm = TRUE),
            wake_min = rowSums(wake),
            worn_min = rowSums(worn),
            weekend = weekday %in% c(1, 7))]   # 1 Sunday, 7 Saturday
days <- subj[, .(SEQN, age = age_in_years_at_screening, gender, cycle = data_release_cycle)][days, on = "SEQN"]
stopifnot(!anyNA(days$age))
days[, in_scope := age >= MIN_AGE & day %in% FULL_DAYS]
days[, main_rule := in_scope & wake_min >= 60 * MIN_WAKE_HOURS]
# The other rule is the first two conditions of Koffman et al.; their third condition needs MIMS, which we do not have.
days[, koffman_rule := in_scope & worn_min >= 1368 & wake_min >= 420]


## 3. Hour and half-hour tables for the adult full days ------------------------
# A bin is used if at least half of its minutes were worn; its steps are scaled to the full bin.
keep <- which(days$in_scope)
bin_table <- function(width) {
  bins <- rbindlist(lapply(seq_len(1440 / width) - 1, function(b) {
    cols <- b * width + seq_len(width)
    s <- S[keep, cols]
    s[!worn[keep, cols]] <- NA
    n <- rowSums(!is.na(s))
    steps <- ifelse(n >= width / 2, rowSums(s, na.rm = TRUE) * width / n, NA)
    data.table(row = keep, bin = b, n_worn = n, steps = steps)
  }))
  bins <- cbind(days[bins$row, .(SEQN, day, weekend)], bins[, .(bin, n_worn, steps)])
  bins[!is.na(steps)]
}
hours <- bin_table(60)
setnames(hours, "bin", "hour")
halfhours <- bin_table(30)


## 4. Checks of the minute files -----------------------------------------------
gap <- !is.na(W) & is.na(S)
gap_rows <- unique(row(S)[gap])
checks <- data.table(
  check = c("minutes with steps but no wear status", "minutes with wear status but no steps",
            "of these, non-wear minutes", "participant-days with such minutes",
            "of these, valid days under the main rule"),
  value = c(sum(!is.na(S) & is.na(W)), sum(gap), sum(W[gap] == 3), length(gap_rows),
            sum(days$main_rule[gap_rows])))
print(checks)
save_table(checks, "data_checks.csv")

# Weekend coding: 1 is Sunday and 7 is Saturday, so mornings should be quieter on those two codes.
morning <- data.table(weekday = steps$PAXDAYWM, full_day = steps$PAXDAYM %in% FULL_DAYS,
                      steps_07_09 = rowSums(S[, 7 * 60 + 1:120], na.rm = TRUE))
morning <- morning[full_day == TRUE, .(steps_07_09 = mean(steps_07_09)), by = weekday][order(weekday)]
print(morning)
save_table(morning, "weekday_check.csv")


## 5. Sample flow and save -----------------------------------------------------
main <- select_days(days, days$main_rule)
flow <- data.table(
  step = c("participants in the step file", "aged 20 or older", "with at least one valid day",
           "with at least 3 valid days (analysed)", "valid days analysed"),
  count = c(uniqueN(days$SEQN), uniqueN(days[age >= MIN_AGE, SEQN]),
            uniqueN(days[main_rule == TRUE, SEQN]), uniqueN(main$SEQN), nrow(main)))
print(flow)
save_table(flow, "sample_flow.csv")
save_data(days, "days")
save_data(hours, "hours")
save_data(halfhours, "halfhours")
