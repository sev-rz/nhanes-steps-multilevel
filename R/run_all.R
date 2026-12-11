# Runs everything in order (20 to 30 minutes). The printed output goes to results/logs.

## 0. Configuration ------------------------------------------------------------
RSCRIPT <- file.path(R.home("bin"), "Rscript")
LOG_DIR <- "results/logs"
SCRIPTS <- c("01_build_data", "02_daily_icc", "03_three_level", "04_mfpca", "05_sensitivity", "06_figures",
             "07_check_article")

dir.create(LOG_DIR, recursive = TRUE, showWarnings = FALSE)
writeLines(capture.output(sessionInfo(package = c("data.table", "lme4"))),   # R and package versions
           file.path(LOG_DIR, "session_info.txt"))


## 1. Tables, models and figures -----------------------------------------------
for (name in SCRIPTS) {
  cat("running", name, "\n")
  log <- file.path(LOG_DIR, paste0(name, ".log"))
  status <- system2(RSCRIPT, file.path("R", paste0(name, ".R")), stdout = log, stderr = log)
  stopifnot(status == 0)
}
