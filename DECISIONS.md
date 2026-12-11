# Decisions and what backs them

Each choice of the analysis, the source that supports it, and whether it is a standard choice or our own.
"Course" means the course study guide and lecture notes (Statistical Methods for Digital Health).

## Data

| Decision | Our choice | Backed by | Standard? |
|---|---|---|---|
| Measurement | ADEPT minute step counts from the course file | Course data; Koffman et al. 2025 computed these steps | Standard (course data) |
| Wear information | NHANES minute wear status and quality flags (`PAXPREDM`, `PAXQFM`) | Koffman et al. 2025 define valid minutes with the same two variables | Standard |
| Valid minute | Wake wear, sleep wear or unknown, without a quality flag | Koffman et al. 2025 | Standard |
| Valid day | Recording days 2 to 8 with at least 10 h of wake wear | Days 1 and 9 are partial by the NHANES protocol; the 10-hour rule is the usual threshold, used by Cui et al. 2023 | Standard |
| Participant | Aged 20 or older with at least 3 valid days | Adults by the usual NHANES age cut; 3 valid days as in Koffman et al. 2025 | Standard |
| Time resolution | Hourly sums (24 points per day) | Course: the study guide's functional examples use activity at hour t, and the instructor's NHANES code smooths with 15-, 30- and 60-minute windows; the example project P7 analyses by clock hour; Aadland et al. 2020 show that the resolution changes reliability | Our choice, tested with 30-minute bins |
| Transformation | log(1 + steps per hour) | Cui et al. 2023 use log(1 + counts); Koffman et al. 2025 use log10(1 + MIMS) | Standard |
| Weekday and weekend | Separate mean profiles for weekdays and weekend days | Matthews et al. 2002 (day-of-week effect); Cui et al. 2023 (day-of-week means) | Standard |

## Models

| Decision | Our choice | Backed by | Standard? |
|---|---|---|---|
| Step 1 | Random intercept for daily totals; ICC; Spearman-Brown for days needed | Course (week 5: ICC, shrinkage weight); Matthews et al. 2002; Shrout and Fleiss 1979 | Standard |
| Step 2 | Participant and day random intercepts for hourly steps (lme4) | Course (nested random intercepts); Bates et al. 2015 | Standard |
| Step 3 | Multilevel FPCA by the method of moments, without smoothing: C_T from products on the same day, C_b from products on two different days of the same participant, C_e = C_T - C_b, then eigenvectors | Course (study guide 5.5 describes exactly this); Di et al. 2009; the example project P8 used the same unsmoothed moments | Standard (course version) |
| Whole day against within day | The covariance shared by two different hours of the same day is the whole-day shift; the rest of the day-to-day variance is within-day | Same idea as the day intercept of step 2, estimated without a model | Our definition, stated in Section 4.1 |
| Baseline for step 3 | Ordinary FPCA of all days pooled | Course (pooled FPCA mixes the levels) | Standard |
| Definition of "within a day" | Day-to-day variation that is not shared by all hours of the day (includes measurement noise) | Without smoothing, short bouts and noise cannot be told apart, so both are within-day | Our convention, stated in Section 4.1 |

## Validation and uncertainty

| Decision | Our choice | Backed by | Standard? |
|---|---|---|---|
| Confidence intervals | Bootstrap over participants (200 resamples; 100 for step 2) | Course; Efron and Tibshirani 1993. Days of one person are not independent, so whole participants are resampled | Standard |
| Validation of step 1 | First 3 valid days against the next 3 (date order), and 3 random days against 3 other random days, each compared with the Spearman-Brown prediction | The example project P7 used both random splits of days and early days against later days; P8 kept 2, 3 or 5 random days; the course asks to split by participant for prediction | Standard, both versions reported |
| Validation of hourly reliability | The same split-half check at each hour | As above | Partly our design |
| Sensitivity analyses | Another valid-day rule, at least 4 valid days, each survey cycle, 30-minute bins | Usual robustness checks; the other rule is the first two conditions of Koffman et al. 2025 | Standard |
| Age groups (H3) | 20-39, 40-59, 60 and older; bootstrap of the oldest minus the youngest | Common age bands; H3 motivated by Xiao et al. 2015 and Huang et al. 2002 | Our grouping |
| Survey weights | Not used | Shares describe the analyzed sample; stated as a limitation | Common in methods papers, stated |

## Choices without a published rule

1. **Hourly resolution.** Other resolutions give other shares (Aadland et al. 2020). Tested with 30-minute bins,
   the instructor's default smoothing window; daily and hourly results are both reported.
2. **Whole-day shift as the covariance shared by two different hours.** A direct, model-free version of the day
   intercept of step 2; the two agree (3% and 2%).
3. **Age bands.** Common bands, not taken from a specific paper.
