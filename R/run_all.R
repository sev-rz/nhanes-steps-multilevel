# Runs everything in order (about 20 minutes). The printed output goes to results/logs.

## 0. Configuration ------------------------------------------------------------
RSCRIPT <- file.path(R.home("bin"), "Rscript")
LOG_DIR <- "results/logs"
SCRIPTS <- c("01_build_data", "02_daily_icc", "03_three_level", "04_mfpca", "05_sensitivity", "06_figures",
             "07_check_article")

dir.create(LOG_DIR, recursive = TRUE, showWarnings = FALSE)


## 1. Tables, models and figures -----------------------------------------------
for (name in SCRIPTS) {
  cat("running", name, "\n")
  status <- system2(RSCRIPT, file.path("R", paste0(name, ".R")),
                    stdout = file.path(LOG_DIR, paste0(name, ".log")), stderr = file.path(LOG_DIR, paste0(name, ".log")))
  stopifnot(status == 0)
}
