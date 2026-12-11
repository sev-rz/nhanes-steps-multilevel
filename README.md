# M8 article: code and materials

Between participants, between days, within a day: a multilevel decomposition of wrist step counts in NHANES 2011-2014.
Author: Sevinch Rakhmon-Zoda. Course: Statistical Methods for Digital Health, MBZUAI, project M8.

The question of project M8 is how much of the variability of a digital-health measurement comes from differences between
participants, from differences between days of the same participant, and from variation within a day. This project answers it
for minute-level step counts of 6,686 adults in NHANES 2011-2014 with three methods from the course, from the simplest to the most detailed:

1. a random-intercept model for daily step totals (intraclass correlation, days needed for a reliable measure);
2. a model with participant and day random intercepts for log hourly steps;
3. multilevel functional principal component analysis (MFPCA) of the 24-hour step profile.

All code is in R. The report is `article/article.pdf`.

## Contents

| Path                      | What it is                                                                                                    |
| ------------------------- | ------------------------------------------------------------------------------------------------------------- |
| `DECISIONS.md`            | Every analysis choice, what backs it, and which choices are our own                                           |
| `R/00_install_packages.R` | Installs the R packages (run once)                                                                            |
| `R/common.R`              | Settings and small helpers shared by all scripts                                                              |
| `R/models.R`              | The three models: daily random intercept, hourly participant and day intercepts, MFPCA                        |
| `R/01_build_data.R`       | Aligns the minute files, defines valid days, builds the day table and the hour table, checks the minute files |
| `R/02_daily_icc.R`        | Step 1: sample description, ICC of daily steps with a bootstrap, split-half validation, reliability curve     |
| `R/03_three_level.R`      | Step 2: participant, day and hour variance of log hourly steps with a bootstrap                               |
| `R/04_mfpca.R`            | Step 3: multilevel FPCA by the method of moments (no smoothing), bootstrap, shapes, pooled FPCA baseline, 30-minute bins, hourly split-half |
| `R/05_sensitivity.R`      | The three steps under another valid-day rule, with at least 4 valid days, in each survey cycle and in three age groups |
| `R/06_figures.R`          | Figures 1 and 2 and supplementary figures S1 and S2, drawn with base R graphics                                |
| `R/07_check_article.R`    | Checks that the numbers quoted in the article are the numbers in the result tables, after rounding           |
| `R/run_all.R`             | Runs everything in order and records the R and package versions in `results/logs/session_info.txt`          |
| `data/raw/`               | The input data (see below)                                                                                    |
| `results/`                | Result tables written by scripts 01 to 05; `results/logs/` keeps their printed output                        |
| `figures/`                | Figures as PDF (`fig1`, `fig2` in the article, `S1` and `S2` in the supplement)                               |
| `article/`                | LaTeX source and PDF of the report (XeLaTeX; fonts Charter, Avenir Next, Menlo, STIX Two Math)                 |

## Data

| File in `data/raw/`              | Content                                                                                                 |
| -------------------------------- | ------------------------------------------------------------------------------------------------------- |
| `nhanes_1440_adeptsteps.csv.xz`  | Step counts provided for the course: one row per participant and recording day, steps per clock minute  |
| `subject-info.csv`               | Age, sex, survey cycle and survey design variables, provided for the course                             |
| `nhanes_1440_PAXPREDM.csv.xz`    | NHANES minute-level wear status (1 wake, 2 sleep, 3 non-wear, 4 unknown), same layout as the step file  |
| `nhanes_1440_PAXQFM.csv.xz`      | NHANES minute-level number of quality flags (0 is a clean minute), same layout as the step file         |

The wear status and the quality flags are the NHANES variables `PAXPREDM` and `PAXQFM` of the minute files
`PAXMIN_G` and `PAXMIN_H` (https://wwwn.cdc.gov/nchs/nhanes/), arranged as one row per participant and day. The step file has no
wear information, so they are needed to tell a minute without the device from a minute without movement.
`xz` reports an unexpected end of the step file after its last complete row; the scripts read the 101,407 complete rows
(11,437 participants). SHA-256 checksums:

```
f66d2b1874cb808e1742ace83dfd3291106b04c358786bfa8d3053334be66e94  nhanes_1440_adeptsteps.csv.xz
993f9664f7f36e3ff0ee0f240d47555f21f8cb8d5dff71694004a76c5224504d  nhanes_1440_PAXPREDM.csv.xz
77d9fd1a11a9eba676110d5bc4e0b506880c14736271291ab0fb177e2683890c  nhanes_1440_PAXQFM.csv.xz
f3b76a9b163ac5b55f3969c88ccf51fbd004b2c17216f2eebe3d398ad260564e  subject-info.csv
```

## How the code is written

- Every script starts with `## 0. Configuration`: packages and constants in capital letters. The numbered sections that follow can be folded in RStudio.
- The three models live in `R/models.R`, so that the main analysis (scripts 02 to 04) and the sensitivity analyses (script 05) fit exactly the same models.
- Functions are small and named after what they return. Comments are kept only where the code does not explain itself.
- `stopifnot()` checks what must be true, for example that the three minute files are aligned.
- Every script is run from the project folder, reads `data/raw` or `data/processed`, and writes its tables to `results/`.

## How to reproduce

1. Open the project folder in RStudio, or `cd` into it, so that it is the working directory.
2. Run `Rscript R/00_install_packages.R` once.
3. Run `Rscript R/run_all.R` (20 to 30 minutes on a laptop with 10 cores, most of it the bootstrap of script 03), or open the scripts 01 to 07 one by one and press Source.
   Each bootstrap resample `b` uses the seed 2026 + `b`, so the results do not depend on the number of cores.
4. Compile `article/article.tex` twice with XeLaTeX, for example `cd article && tectonic article.tex`.

The scripts read the compressed files with `xz` through `data.table::fread`, so `xz` must be on the path (it is on macOS and Linux;
on Windows it comes with Git for Windows or Rtools). The bootstraps use `parallel::mclapply`, which runs on one core on Windows, so
`run_all.R` takes several times longer there.

R packages: data.table, lme4. The figures need no plotting package. The results in this repository were produced with R 4.6.2;
`results/logs/session_info.txt` lists the package versions.
