# Baseline Nowcasting to Monitor Cyclosporiasis in New York City, 2026

Code and aggregated data to nowcast cyclosporiasis cases in New York City (NYC) with the
[baselinenowcast](https://CRAN.R-project.org/package=baselinenowcast) R package, to
account for [reporting delays](#glossary).
This repository accompanies the manuscript of the same name (in preparation).

<img width="968" height="375" alt="image" src="https://github.com/user-attachments/assets/407a5d8c-e185-4137-8d63-073c463a4273" />

*Cases reported as of July 14, 2026 showed a misleading decline. The nowcast showed a
second peak, consistent with the eventual counts.*

The scripts take daily case counts by reference date (for example, diagnosis date) and
report date, and support a yearly routine:
* **Before the season,** choose settings from [past seasons](#glossary) and check how
  nowcasts made with those settings would have performed.
* **During the season,** use those settings daily to nowcast recent
  [7-day totals](#glossary) and their [prediction intervals](#glossary).
* **After the season,** evaluate how the nowcasts performed compared with the cases
  eventually reported.

The default settings reproduce the manuscript's results and figures. To apply the
scripts to other data, see [Using your own data](#using-your-own-data).

## Data
`cyc_counts_nyc.csv` contains aggregated counts of cyclosporiasis cases from the NYC
Health Department's surveillance data. The file covers diagnosis dates from January 1,
2023 to August 31, 2026, and reports received through September 30, 2026 (extracted
October 1, 2026). There is one row per pair of dates:
* `reference_date`: diagnosis date (date the specimen that tested positive was collected).
* `report_date`: date the first positive laboratory result was received.
* `count`: number of NYC residents with that diagnosis date and report date.

Dates are in YYYY-MM-DD format (for example, 2023-01-02). Re-saving the file in Excel
can change the date format, and the scripts will then reject the file.

## Reproducing the analysis
Our analysis defines the cyclosporiasis season as May through August, chooses settings
from the 2023–2025 seasons, uses those settings to nowcast the 2026 season, then
evaluates the 2026 nowcasts after the season ends.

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
4. Run the scripts in this order. In each script, run everything above the `RUN` line once,
   then run the script's steps one at a time. Below the `RUN` line, lines starting with
   `##` explain a step. A line starting with a single `#` is optional code, which runs once
   the `#` is removed.
   * `nowcast.R`: loads the settings and data, then makes the nowcast, a figure
     comparing the current season's weekly counts and nowcasts with past seasons, and a
     flipbook of recent past nowcasts compared with their [eventual totals](#glossary).
   * `descriptive_figures.R`: makes seasonality, day-of-week, and reporting-delay figures.
   * `parameter_sweep.R`: compares 20 combinations to help you choose two model
     settings. The sweep takes several hours and saves its results to
     `parameter_sweep.rds`, which later runs reuse. You can skip the sweep, since the
     chosen settings are already in the configuration.
   * `evaluation.R`: evaluates the nowcasts for the 2023–2025 seasons and the 2026
     season, compares the 2026 season's reporting delays and nowcast accuracy with the
     earlier seasons, and makes a post-season flipbook. The first run takes an hour or
     more. The script saves the past nowcasts to `past_nowcasts.rds`, and later runs
     reuse that file unless the data, settings, code, or baselinenowcast version change.
     The file also records each as-of date on which the model could not make a nowcast,
     and how many retrospective nowcasts the prediction intervals were estimated from
     (`fit_cyc$asof_status`). Step 1 prints this information as tables and a figure.

By default, the scripts nowcast [as of](#glossary) July 14, 2026, the date used in the manuscript,
using only reports received by then. To nowcast as of another date in our data, set
`asof` in the configuration to a date from April 20, 2023 (the first date with the
amount of past data the settings require) to August 31, 2026. For daily nowcasts on
current data, see [Real-time daily nowcasting](#real-time-daily-nowcasting-nowcastr).

## Using your own data
Most settings in the configuration (`CFG`, at the top of `nowcast.R`) were chosen from
our data. To choose your own, work through the stages below in order, since each stage
uses the settings chosen in earlier stages. After changing a setting, run the `CFG` block
again.

### Load your data (`nowcast.R`)
* Start your data a few months before your earliest past season. The scripts nowcast
  each past season to choose the settings, and each nowcast needs the preceding weeks
  of data.
* Format your daily counts with the same three columns as ours (see [Data](#data)), and
  point `data_file` to the file. Every row's `report_date` must be on or after its
  `reference_date`.
* Set `record_start`, `record_end`, and `reports_through` to the first and last
  reference dates and the last report date your data cover.
* Set `disease`, `jurisdiction`, and `reference_label` (the name of your reference date,
  for example "diagnosis date") for the figure text.

Load the data in `nowcast.R` and check the printed case count and dates.

### Choose settings by judgment (`nowcast.R`)
* `pi_levels`: the two prediction interval levels to report (for example, 50% and 80%).
  Table columns and figure labels are named for these levels. This README uses the names
  for 50% and 80%, such as `cover80_pct`.
* `draws`: the number of values the model simulates for each nowcast (for example,
  1,000). The nowcast and prediction intervals summarize these values. More
  draws make the nowcast and prediction intervals more precise but take longer.
* `seed`: makes the simulated values repeatable, so reruns give the same results.

### Describe your data (`descriptive_figures.R`)
* `season_months`: the months you treat as [in season](#glossary). Some diseases have a standard
  surveillance season, such as October through mid-May for influenza in the United
  States. Otherwise, the seasonality figure (`f1`) shows weekly counts across all years
  of your data to help you decide. A season may cross the new year, as `c(10L, 5L)`
  does, and each season is then named by its starting year. For a disease without a
  seasonal pattern, set `season_months = NULL`. Every date is then in season, and seasons
  are calendar years.
* `past_years`: the past seasons used to choose the model settings.
* `max_delay`: the delay by which 99% of cases in the past seasons were reported, from
  the reporting-completeness curve (`f3`, the `delay_days` value in the 0.99 row of
  `f3$thresholds`). The nowcast estimates the cases reported within `max_delay` days of
  their reference date. Reports that arrive later are left out.

### Choose the model settings (`parameter_sweep.R`)
`scale_factor` sets how much past data each nowcast uses, as a multiple of `max_delay`,
and `prop_delay` sets the proportion of that past data used to estimate the reporting
delay. The rest is used to estimate the nowcast's uncertainty, which determines how wide
each prediction interval is. The sweep compares 20 combinations on the past seasons. Use
`fig_select` and `tab_settings` to choose. First, look for combinations with a low
`Mean WIS` (the [weighted interval score](#glossary), a measure of nowcast error). Among
these, look for combinations whose `50% PI coverage (%)` and `80% PI coverage (%)`
columns are near 50 and 80. Then set `scale_factor` and `prop_delay` in `CFG`.

### Check performance on past seasons (`evaluation.R`)
The script rebuilds the nowcast that would have been made on each in-season day, using
only the reports available then, and compares the past seasons' nowcasts with their
eventual totals:
* `val_past$by_horizon` and `val_past$by_year_horizon`: the `cover50_pct` and `cover80_pct`
  columns give how often the 50% and 80% prediction intervals contained the eventual total,
  by [horizon](#glossary) and by season.
* `reported_band_table(val_past)`: the accuracy of the nowcast and of the reported count for
  weeks with each number of cases reported so far. Set `min_obs_nowcast` to the smallest
  number of reported cases at which the "Closer to the eventual total" row reads "nowcast".
  Below that count, the nowcast for the most recent week is withheld.
* `fig_cov_wis`: prediction interval [coverage](#glossary) and the weighted interval score
  by horizon,
  with the score split into prediction interval width (dispersion), over-prediction, and
  under-prediction.
* `fig_runday`: accuracy by the day of the week the nowcast is run, to show if any run
  days should be avoided.

### Real-time daily nowcasting (`nowcast.R`)
Set `asof`, `record_end`, and `reports_through` to `NULL` (under "Routine run" in
`CFG`), then run `nowcast.R` daily during the season. Each run nowcasts as of yesterday,
using the reports received through yesterday.

### After the season (`evaluation.R`)
Set `eventual_days_final` to the delay by which nearly all of that season's cases were
reported, such as its 99% delay, read from the season's own reporting-completeness curve
(the `delay_days` value in the 0.99 row of `f3_ps$thresholds` in
`descriptive_figures.R`). The delay must be at least `max_delay`. The evaluation then
counts reports that arrive after `max_delay`, which the nowcast leaves out. To evaluate
the season's last 7-day periods, `reports_through` must be at least `eventual_days_final`
days after `record_end`. Then run `evaluation.R` to compare the season's nowcasts with
their eventual totals.

### Before the next season
Set `current_year` to the next season, and choose `past_years`, the past seasons used to
choose the settings. Then repeat the stages from
[Describe your data](#describe-your-data-descriptive_figuresr) through
[Check performance on past seasons](#check-performance-on-past-seasons-evaluationr)
before the season starts.

## Glossary
* **7-day total:** cases with reference dates in the 7 days ending on a given date.
* **As-of date:** the last report date used, and the last day of the most recent
  7-day period in the nowcast.
* **Coverage:** how often a prediction interval contains the eventual total.
* **Eventual total:** a 7-day total that counts cases reported within `max_delay` days of
  the reference date (provisional, used to choose and check the settings) or
  `eventual_days_final` days (final, used to evaluate a season after it ends). Nowcasts
  are compared with the eventual total.
* **Horizon:** days between the end of a 7-day period and the as-of date, such as 0 (same
  week), 7 (1 week prior), and so on for each multiple of 7 less than `max_delay`.
* **In season:** the months set by `season_months`. The evaluation uses only nowcasts made
  in these months, for 7-day periods that end in these months.
* **Past and current seasons:** the past seasons used to choose the settings
  (`past_years`), and the season in which the settings are used in real time and then
  evaluated after the season ends (`current_year`).
* **Prediction interval (PI):** a range of likely values for the eventual total, taken
  from the nowcast's simulated 7-day totals. An 80% PI runs from the 10th to the 90th
  percentile of those totals and should contain the eventual total about 80% of the time.
* **Reporting delay:** days from reference date to report date.
* **Week of the year:** the standard Sunday–Saturday epidemiological (MMWR) week, numbered
  from the start of the year. The weekly figures use these weeks. To use another week
  definition, adapt `.mmwr_week()` and `.mmwr_week_ending()`.
* **WIS (weighted interval score):** nowcast error, in cases, computed from 23 quantiles
  of the simulated 7-day totals. Lower is better. Each prediction interval formed by the
  quantiles is scored by the prediction interval's width, plus a penalty that grows with
  how far the eventual total falls outside the prediction interval. WIS has three
  components: prediction interval width (dispersion), over-prediction, and
  under-prediction.

## License
This project is licensed under the Apache License, Version 2.0. See the [LICENSE](LICENSE)
file for details.

## Contact us
You can open an issue on this repository, and we'll follow up as soon as we can.
Alternatively, you can contact the manuscript's corresponding author
(sgreene4@health.nyc.gov).

## Communications disclaimer
With regard to GitHub platform communications, staff from the NYC Health Department
are authorized to answer specific questions of a technical nature with regard to this
repository. Staff may not disclose private or sensitive data.
