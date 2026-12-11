# Settings and helpers shared by all scripts. Every script is run from the project folder.

library(data.table)

RAW_DIR        <- "data/raw"
DATA_DIR       <- "data/processed"
RES_DIR        <- "results"
MIN_AGE        <- 20
FULL_DAYS      <- 2:8   # recording days 1 and 9 are partial
MIN_WAKE_HOURS <- 10    # a valid day has at least 10 h of clean wake wear
MIN_DAYS       <- 3     # a participant needs at least 3 valid days
MIN_WORN       <- 30    # an hour is used if at least 30 of its minutes were worn
SEED           <- 2026
N_BOOT         <- 200
N_CORES        <- if (.Platform$OS.type == "windows") 1 else max(1, parallel::detectCores() - 2)  # mclapply forks

dir.create(RES_DIR, showWarnings = FALSE)
dir.create(DATA_DIR, recursive = TRUE, showWarnings = FALSE)
options(width = 200)


read_minutes <- function(file) {
  # xz reports an unexpected end of the step file after its last complete row; the rows read are kept.
  fread(cmd = sprintf("xz -dc '%s' 2>/dev/null || true", file.path(RAW_DIR, file)), showProgress = FALSE)
}

read_data  <- function(name) readRDS(file.path(DATA_DIR, paste0(name, ".rds")))
save_data  <- function(x, name) saveRDS(x, file.path(DATA_DIR, paste0(name, ".rds")))
save_table <- function(x, name) fwrite(x, file.path(RES_DIR, name))
read_table <- function(name) fread(file.path(RES_DIR, name))

print_rounded <- function(x, digits = 3) {
  print(x[, lapply(.SD, function(z) if (is.numeric(z)) round(z, digits) else z)])
}

# Valid days of the analysed adults under a day rule and a minimum number of valid days.
select_days <- function(days, day_ok, min_days = MIN_DAYS) {
  d <- days[day_ok]
  d[, n_valid := .N, by = SEQN]
  d[n_valid >= min_days]
}

# Resampled participants get new ids, so a participant drawn twice counts as two people.
resample_ids <- function(ids) sample(unique(ids), replace = TRUE)

stack_resample <- function(d, draw) {
  setkey(d, SEQN)
  out <- d[.(draw), allow.cartesian = TRUE]
  out[, SEQN := rep(seq_along(draw), times = d[.(draw), .N, by = .EACHI]$N)]
  out
}

spearman_brown <- function(icc, k) k * icc / (1 + (k - 1) * icc)
days_needed    <- function(icc, r) ceiling(r * (1 - icc) / (icc * (1 - r)))
