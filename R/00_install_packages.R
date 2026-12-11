# Installs the packages used in the project. Run once.

PACKAGES <- c("data.table", "lme4", "refund")

missing <- setdiff(PACKAGES, rownames(installed.packages()))
if (length(missing) > 0) install.packages(missing)
stopifnot(all(PACKAGES %in% rownames(installed.packages())))
cat("all packages are ready\n")
