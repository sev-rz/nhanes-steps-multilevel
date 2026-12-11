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
| Time resolution | Hourly sums (24 points per day) | Course (choose the representation); Aadland et al. 2020 show that the resolution changes reliability | Our choice |
| Transformation | log(1 + steps per hour) | Cui et al. 2023 use log(1 + counts); Koffman et al. 2025 use log10(1 + MIMS) | Standard |
| Weekday and weekend | Separate mean profiles for weekdays and weekend days | Matthews et al. 2002 (day-of-week effect); Cui et al. 2023 (day-of-week means) | Standard |

## Models

| Decision | Our choice | Backed by | Standard? |
|---|---|---|---|
| Step 1 | Random intercept for daily totals; ICC; Spearman-Brown for days needed | Course (week 5: ICC, shrinkage weight); Matthews et al. 2002; Shrout and Fleiss 1979 | Standard |
| Step 2 | Participant and day random intercepts for hourly steps (lme4) | Course (nested random intercepts); Bates et al. 2015 | Standard |
| Step 3 | Multilevel FPCA with `refund::mfpca.face` | Course (week 5: MFPCA); Di et al. 2009; Cui et al. 2023 (fast version, NHANES) | Standard |
| Smoothing in step 3 | Penalized splines with 12 knots; penalty chosen by the package | Xiao et al. 2016 (FACE smoother); Ruppert 2002 (penalized splines) | **Our choice of 12.** The package default (35) needs more points than 24, and Ruppert's rule would give 6. We report 8, 12 and 16 knots. |
| Participant share without smoothing | Products of residuals from two different days of the same participant | Di et al. 2009 (method of moments) | Standard |
| Baseline for step 3 | Ordinary FPCA of all days pooled | Course (pooled FPCA mixes the levels) | Standard |
| Definition of "within a day" | Residual after the shared rhythm and the participant and day deviations | Matches the noise term of Di et al. 2009 and Cui et al. 2023 | Our convention, stated in Section 4.1 |

## Validation and uncertainty

| Decision | Our choice | Backed by | Standard? |
|---|---|---|---|
| Confidence intervals | Bootstrap over participants (200 resamples; 100 for step 2) | Course; Efron and Tibshirani 1993. Days of one person are not independent, so whole participants are resampled | Standard |
| Validation of step 1 | First 3 valid days against the next 3, compared with the Spearman-Brown prediction from the same days | Spearman-Brown is standard; the split in date order is our design | Partly our design |
| Validation of hourly reliability | The same split-half check at each hour | As above | Partly our design |
| Sensitivity analyses | Another valid-day rule, at least 4 valid days, each survey cycle, 8 and 16 knots | Usual robustness checks; the other rule is the first two conditions of Koffman et al. 2025 | Standard |
| Age groups (H3) | 20-39, 40-59, 60 and older; bootstrap of the oldest minus the youngest | Common age bands; H3 motivated by Xiao et al. 2015 and Huang et al. 2002 | Our grouping |
| Survey weights | Not used | Shares describe the analyzed sample; stated as a limitation | Common in methods papers, stated |

## Choices without a published rule

1. **12 knots for the MFPCA smoother.** It decides how short a day deviation can be before it counts as noise.
   The day and noise shares change with it; the participant share does not. Reported as a range.
2. **Hourly resolution.** Other resolutions give other shares (Aadland et al. 2020). Daily and hourly results are both reported.
3. **Split-half in date order.** A design choice that makes the check sensitive to change over the week.
4. **Age bands.** Common bands, not taken from a specific paper.
