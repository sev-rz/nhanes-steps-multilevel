# Decisions and what backs them

Each choice of the analysis, the source that supports it, and whether it is a standard choice or our own.
"Course" means the course study guide and lecture notes (Statistical Methods for Digital Health); numbers such as 5.5
are study-guide sections, and "project guide" is the course document that lists the projects (M8 and its rules).

## Data

| Decision | Our choice | Backed by | Standard? |
|---|---|---|---|
| Measurement | ADEPT minute step counts from the course file | Course data; Koffman et al. 2025 computed these steps | Standard (course data) |
| Wear information | NHANES minute wear status and quality flags (`PAXPREDM`, `PAXQFM`) | Koffman et al. 2025 define valid minutes with the same two variables | Standard |
| Valid minute | Wake wear, sleep wear or unknown, without a quality flag | Koffman et al. 2025 | Standard |
| Valid day | Recording days 2 to 8 with at least 10 h of wake wear | Course 7.2 (non-wear is missing, not zero; report wear time and the rule for including a day); days 1 and 9 are partial by the NHANES protocol; the 10-hour rule is the usual threshold, used by Cui et al. 2023 | Standard |
| Participant | Aged 20 or older with at least 3 valid days | Adults by the usual NHANES age cut; 3 valid days as in Koffman et al. 2025 | Standard |
| Time resolution | Hourly sums (24 points per day) | Course 7.1 (long intervals hide short bouts) and 7.3 (choose the interval length for the feature studied; clock time compares schedules); the instructor's NHANES code smooths with 15-, 30- and 60-minute windows; the example project P7 analyses by clock hour; Aadland et al. 2020 show that the resolution changes reliability | Our choice, tested with 30-minute bins |
| Transformation | log(1 + steps per hour) | Course 7.6 (log(1 + A) transform); Cui et al. 2023 use log(1 + counts); Koffman et al. 2025 use log10(1 + MIMS) | Standard |
| Weekday and weekend | Separate mean profiles for weekdays and weekend days | Course 7.5 (analyse separately or add a day-type covariate) and 5.3 (a lazy Sunday is day-level variation unless weekend is a covariate); Matthews et al. 2002 (day-of-week effect); Cui et al. 2023 (day-of-week means) | Standard |

## Models

| Decision | Our choice | Backed by | Standard? |
|---|---|---|---|
| Step 1 | Random intercept for daily totals; ICC; Spearman-Brown for days needed | Course 5.1 (random intercept, ICC), 5.2 (shrinkage weight w_D, the same formula as Spearman-Brown) and 7.5 (reliability R_D of a D-day average); Matthews et al. 2002; Shrout and Fleiss 1979 | Standard |
| Step 2 | Participant and day random intercepts for hourly steps (lme4) | Course 5.1 random intercept, with a second intercept for the day level of the three levels named at the start of Week 5; Bates et al. 2015 | Standard |
| Step 3 | Multilevel FPCA by the method of moments, without smoothing: C_T from products on the same day, C_b from products on two different days of the same participant, C_e = C_T - C_b, then eigenvectors | Course 5.3 (the covariance identities) and 5.5 (describes exactly this estimator); course 2.2 and 7.3 (functional does not mean smooth; heavy smoothing hides real starts and stops); Di et al. 2009; the example project P8 used the same unsmoothed moments | Standard (course version) |
| Day level against within day | The covariance shared by two different hours of the same day is the day level; the rest of the day-to-day variance is within-day. The covariance by distance between hours shows whether the day level is a shift of the whole day | Same idea as the day intercept of step 2, estimated without a model | Our definition, stated in Section 5.1 |
| Baseline for step 3 | Ordinary FPCA of all days pooled | Course 5.5 and 7.6 (pooled FPCA mixes people and days); project guide 4.5 (every project needs a meaningful baseline) | Standard |
| Definition of "within a day" | Day-to-day variation that is not shared by all hours of the day (includes measurement noise) | Course 5.3 (the day deviation includes measurement error unless it is modeled separately); without smoothing, short bouts and noise cannot be told apart, so both are within-day | Our convention, stated in Section 4.1 |

## Validation and uncertainty

| Decision | Our choice | Backed by | Standard? |
|---|---|---|---|
| Confidence intervals | Bootstrap over participants (200 resamples; 100 for step 2) | Course 2.11 (resampling at the participant level, a bootstrap that respects the design); project guide 4.5 and 4.6 (participant-level validation and uncertainty); Efron and Tibshirani 1993. Days of one person are not independent, so whole participants are resampled | Standard |
| Validation of step 1 | First 3 valid days against the next 3 (date order), and 3 random days against 3 other random days, each compared with the Spearman-Brown prediction | Course 7.5 (a claim such as "four days give reliability 0.8" holds only under the model's assumptions, so we test them); the example project P7 used both random splits of days and early days against later days; P8 kept 2, 3 or 5 random days; the course asks to split by participant for prediction | Standard, both versions reported |
| Validation of hourly reliability | The same split-half check at each hour | As above | Partly our design |
| Sensitivity analyses | Another valid-day rule, at least 4 valid days, each survey cycle, 30-minute bins | Usual robustness checks; course 7.1 for the bin width; the other rule is the first two conditions of Koffman et al. 2025 | Standard |
| Age groups (H3) | 20-39, 40-59, 60 and older; bootstrap of the oldest minus the youngest | Common age bands; H3 motivated by Xiao et al. 2015 and Huang et al. 2002 | Our grouping |
| Survey weights | Not used | Course 7.10 (weights are for U.S. population estimates; the analysed sample can differ); shares describe the analyzed sample; stated as a limitation | Common in methods papers, stated |

## Choices without a published rule

1. **Hourly resolution.** Other resolutions give other shares (Aadland et al. 2020). Tested with 30-minute bins,
   the instructor's default smoothing window; daily and hourly results are both reported.
2. **Day level as the covariance shared by two different hours.** A direct, model-free version of the day
   intercept of step 2 (3% and 2%). Both average the covariance over all pairs of hours, so their agreement is
   expected. The covariance by distance shows that it comes from hours up to about 4 hours apart; hours 7 or more
   hours apart have a slightly negative covariance (-0.8% of the variance), so whole days do not shift.
3. **Age bands.** Common bands, not taken from a specific paper.

## Open points for the defense

After the final review I found some wording problems in the article and decided to run one more check to improve
it. The remaining wording points will be addressed in the defense presentation, not in the submitted text.
