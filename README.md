# Baseline Nowcasting to Monitor Cyclosporiasis in New York City, 2026

Code and aggregated data to nowcast cyclosporiasis cases in New York City (NYC) using the
[baselinenowcast](https://CRAN.R-project.org/package=baselinenowcast) R package.
This repository accompanies the manuscript of the same name (in preparation).

<img width="968" height="375" alt="image" src="https://github.com/user-attachments/assets/407a5d8c-e185-4137-8d63-073c463a4273" />

The scripts take daily case counts by reference date (for example, diagnosis date) and
report date and can be used to:
* nowcast a seasonal disease's recent 7-day totals and their prediction intervals each
  day in season;
* choose settings from past seasons, including the months when the disease is considered
  in season, the maximum reporting delay, the amount of past data used for model training
  (`scale_factor`), and the proportion of it used to estimate the reporting delay
  (`prop_delay`);
* evaluate past nowcasts, rebuilt from the reports available on each past date and scored
  against the cases eventually reported.

The default settings reproduce the manuscript's results and figures. To apply the
scripts to other data, see [Using your own data](#using-your-own-data).

## Reproducing the analysis
Our analysis defines the cyclosporiasis season as May through August, chooses settings
from the 2023–2025 seasons, and tests them on 2026.

1. Download this repository (Code → Download ZIP, then unzip it) or clone it with Git.
2. Set the repository folder as R's working directory (in RStudio: Session → Set Working
   Directory → Choose Directory).
3. Install the packages. We used R 4.3.2 and the package versions below. The scripts need
   `ggplot2` 4.0 or later.
   ```r
   install.packages(c("data.table", "ggplot2", "patchwork", "remotes"))   # data.table 1.18.6.1, ggplot2 4.0.3, patchwork 1.3.2
   remotes::install_version("baselinenowcast", version = "0.2.0")
   remotes::install_version("scoringutils", version = "2.3.0")
   install.packages("gifski")   # optional, for the animated flipbook (1.32.0.2)
   ```
4. Run `nowcast.R`. In each script, run everything above the `RUN` line once, then run
   the steps in order. `nowcast.R` loads the settings and data, then produces the
   nowcast, a figure comparing this season's weekly counts and nowcasts with earlier
   seasons, and a flipbook of recent past nowcasts against their eventual totals.
5. Run the other scripts in this order:
   * `descriptive_figures.R`: seasonality, day-of-week, and reporting-delay figures.
   * `parameter_sweep.R`: compares 20 combinations of `scale_factor` and `prop_delay`.
     It takes several hours, so run it overnight. It saves its results to
     `parameter_sweep.rds` and loads that file on later runs. You can skip this script,
     since the chosen setting is already in the configuration.
   * `evaluation.R`: scores the chosen setting on the 2023–2025 seasons. It then scores the
     2026 season the same way, compares its reporting delays and nowcast accuracy with the
     earlier seasons, and shows each week's 2026 nowcast against the eventual totals in a
     post-season flipbook. The first run can take an hour or more. It saves its results
     to `past_nowcasts.rds`, and later runs reuse them unless the data, settings, code, or
     baselinenowcast version change.

By default, the scripts nowcast as of July 14, 2026, the date used in the manuscript,
using only reports received by then. To nowcast as of another date in our data, set
`asof` in the configuration to a date from April 20, 2023 to August 31, 2026. April 20
is the first date with enough past data to train the model. For daily nowcasts on current data, see
[Real-time daily nowcasting](#real-time-daily-nowcasting).

## Data
`cyc_counts_nyc.csv` contains counts of NYC cyclosporiasis cases, aggregated from the NYC
Health Department's case surveillance data. It covers diagnosis dates from January 1,
2023 to August 31, 2026, and reports received through September 30, 2026 (extracted
October 1, 2026). There is one row per pair of dates:
* `reference_date`: diagnosis date (date the specimen that tested positive was collected)
* `report_date`: date the first positive laboratory result was received
* `count`: number of NYC residents with that diagnosis date and report date

Dates are in YYYY-MM-DD format (for example, 2023-01-02). Re-saving the file in Excel
can change the date format, and the scripts will then reject it.

## Using your own data
Most settings in the configuration (`CFG`, at the top of `nowcast.R`) were chosen from
our data. To choose your own, work through the stages below in order, since each uses
the settings chosen before it. After changing a setting, run the `CFG` block again.

### Load your data (`nowcast.R`)
* Format your daily counts with the same three columns as ours (see [Data](#data)), and
  point `data_file` to them. Every row's `report_date` must be on or after its
  `reference_date`.
* Start your data a few months before the first season you want to evaluate, since each
  nowcast is trained on past data.
* Set `record_start`, `record_end`, and `reports_through` to the first and last
  reference dates and the last report date your data cover. For a real-time nowcast,
  with data through yesterday, set `record_end` and `reports_through` to `NULL`.
* Set `disease`, `jurisdiction`, and `reference_label` (the name of your reference date,
  for example "diagnosis date") for the figure text.

Run Step 1 of `nowcast.R` and check the case count and dates it prints.

### Describe your data (`descriptive_figures.R`)
* `season_months`: the months you treat as in season. Some diseases have a standard
  surveillance season, such as October through March for respiratory diseases.
  Otherwise, the seasonality figure (`f1`, Step 2) shows weekly counts across the record
  to help you decide. A season may cross the new year, as `c(10L, 3L)` does, and each
  season is then named by the year it starts. For a disease without a seasonal pattern,
  set `season_months = NULL`. Every date is then in season, and seasons are calendar years.
* `train_years`: the past seasons used to choose the model settings.
* `max_delay`: the delay by which 99% of cases in the training seasons were reported,
  from the reporting-completeness curve (`f3`, Step 4, the 0.99 row of
  `f3$thresholds`). The model leaves out reports that arrive after this delay.

### Choose the model settings (`parameter_sweep.R`)
`scale_factor` sets how much past data the model is trained on, and `prop_delay` sets the
proportion of it used to estimate the reporting delay. The sweep scores 20 combinations
on the training seasons and takes several hours. Choose the combination with the lowest
weighted interval score among those whose 50% and 80% prediction intervals contain the
eventual total close to 50% and 80% of the time (`fig_select`, Step 4, and
`tab_settings`, Step 5).

### Check performance on past seasons (`evaluation.R`)
Step 1 rebuilds the nowcast that would have been made on each in-season day, using only
the reports available then. This takes an hour or more. Step 2 scores the training seasons'
nowcasts against their eventual totals:
* `val_tr$by_horizon` and `val_tr$by_year_horizon`: how often the 50% and 80% prediction
  intervals contained the eventual total, by horizon and by season. These show how far to
  trust each horizon.
* `fig_cov_wis`: prediction interval coverage and the weighted interval score by horizon,
  with the score split into interval width, over-prediction, and under-prediction.
* `fig_runday`: accuracy by the day of the week the nowcast is run, which shows the days
  to avoid.
* `reported_band_table(val_tr)`: the accuracy of the nowcast and of the reported count at
  each number of reported cases. Use it to set `min_obs_nowcast`, the number of reported
  cases below which the same-week nowcast is withheld because the nowcast is less
  accurate than the reported count.

### Real-time daily nowcasting
Set `asof`, `record_end`, and `reports_through` to `NULL` (the commented lines under
"Routine run" in `CFG`), then run `nowcast.R` each day in season. Each run nowcasts as of
yesterday, using the reports received through yesterday.

### After the season
Set `holdout_year` to the season you nowcast. Set `eventual_days_final` to a delay at
least as long as `max_delay` by which nearly all of that season's cases were reported,
such as its 99% delay, read from the season's own reporting-completeness curve
(`f3_ps$thresholds`, Step 4 of `descriptive_figures.R`). The scores then count reports
that arrive after `max_delay`, which the model leaves out. To score the season's last
7-day periods, `reports_through` must be at least this many days after `record_end`. Then run Step 3 of `evaluation.R` to score the
season's nowcasts against what was eventually reported.

### Other settings
Set these by judgment:
* `pi_levels`: the prediction interval levels to report (for example, 50% and 80%).
* `draws`: the number of simulated values per nowcast (for example, 1,000). More draws
  reduce simulation noise in the prediction intervals but take longer.
* `seed`: fixes the random draws, so reruns give the same results.

## Glossary
* **Reporting delay:** days from reference date to report date.
* **As-of date:** the last report date used, and the last day of the most recent
  7-day period nowcast.
* **7-day total:** cases with reference dates in the 7 days ending on a given date.
* **Horizon:** days between the end of a 7-day period and the as-of date: 0 (same week),
  7 (1 week prior), and so on for each multiple of 7 less than `max_delay`.
* **Eventual total:** a 7-day total that counts cases reported within `max_delay` days of
  the reference date (provisional, used during the season) or `eventual_days_final` days
  (final, used after it). Nowcasts are scored against it.
* **Prediction interval (PI):** the range holding the middle of the nowcast's simulated
  7-day totals. An 80% PI runs from the 10th to the 90th percentile and should contain the
  eventual total about 80% of the time.
* **Coverage:** how often a prediction interval contains the eventual total.
* **WIS (weighted interval score):** nowcast error, in cases, computed from 23 quantiles
  of the simulated 7-day totals. Lower is better. Each prediction interval formed by the
  quantiles is scored by its width, plus a penalty that grows with how far the eventual
  total falls outside it. WIS has three components: dispersion (interval width),
  over-prediction, and under-prediction.
* **Week of the year:** the standard Sunday–Saturday epidemiological (MMWR) week, numbered
  from the start of the year. The weekly figures use these weeks. To use another week
  definition, adapt `.mmwr_week()`, `.mmwr_year()`, and `.mmwr_week_ending()`.
* **In season:** the months set by `season_months`. The evaluation uses only nowcasts made
  in these months and 7-day periods that end in them.
* **Training and holdout seasons:** the past seasons used to choose the settings
  (`train_years`), and the season nowcast in real time and evaluated after it ends
  (`holdout_year`).

## License
This project is licensed under the Apache License, Version 2.0. See the [LICENSE](LICENSE) file for details.

## Contact us
You can open an issue on this repository, and we'll follow up as soon as we can.
Alternatively, you can contact the manuscript's corresponding author (sgreene4@health.nyc.gov).

## Communications disclaimer
With regard to GitHub platform communications, staff from the NYC Health Department
are authorized to answer specific questions of a technical nature with regard to this repository.
Staff may not disclose private or sensitive data.
