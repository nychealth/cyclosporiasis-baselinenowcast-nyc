# Baseline Nowcasting to Monitor Cyclosporiasis in New York City, 2026

Code and aggregated data to nowcast cyclosporiasis cases in New York City (NYC) with the
[baselinenowcast](https://CRAN.R-project.org/package=baselinenowcast) R package, to
account for reporting delays.
This repository accompanies the manuscript of the same name (in preparation).

[screenshot]

*Cases reported as of July 14, 2026 showed a misleading decline. The nowcast showed a
second peak, consistent with the eventual counts.*

The scripts take daily case counts by reference date (for example, diagnosis date) and
report date, and support a yearly routine:
* **Before the season,** choose settings from past seasons and check how nowcasts made
  with those settings would have performed.
* **During the season,** use those settings daily to nowcast recent 7-day totals and
  their prediction intervals. Plot the current nowcast alongside past seasons, and show
  recent performance with a flipbook of earlier nowcasts compared with their eventual
  totals. The figure and flipbook can support leadership briefings.
* **After the season,** evaluate how the nowcasts performed compared with the cases
  eventually reported.

The default settings reproduce the manuscript's results and figures. To apply the
scripts to other data, see [Using your own data](#using-your-own-data).

## Data
`cyc_counts_nyc.csv` contains aggregated counts of cyclosporiasis cases from the NYC
Health Department's surveillance data. The file covers diagnosis dates from January 1,
2023 to August 31, 2026, and reports received through September 30, 2026 (extracted
October 1, 2026). There is one row per pair of dates, in YYYY-MM-DD format:
* `reference_date`: diagnosis date (date the specimen that tested positive was collected).
* `report_date`: date the first positive laboratory result was received.
* `count`: number of NYC residents with that diagnosis date and report date.

## Reproducing the analysis
Our analysis defines the cyclosporiasis season as May through August, chooses settings
from the 2023–2025 seasons, uses those settings to nowcast the 2026 season, then
evaluates the 2026 nowcasts after the season ends.

1. Download this repository (Code → Download ZIP, then unzip the file) or clone the
   repository with Git.
2. Set the repository folder as R's working directory (in RStudio: Session → Set Working
   Directory → Choose Directory).
3. Install the packages. We used R 4.3.2 and the package versions below. The scripts need
   `ggplot2` 4.0 or later.
   ```r
   install.packages(c("data.table", "ggplot2", "patchwork", "remotes"))   # data.table 1.18.6.1, ggplot2 4.0.3, patchwork 1.3.2
   remotes::install_version("baselinenowcast", version = "0.2.0")
   remotes::install_version("scoringutils", version = "2.3.0")
   install.packages("gifski")   # optional, for the animated flipbook (1.32.0.2)
   install.packages("ggridges") # optional, for the post-season delay distribution figure (0.5.7)
   ```
4. Run the scripts in this order. In each script, run everything above the `RUN` line once,
   then run the steps below the `RUN` line one at a time. Lines starting with `##` explain
   a setting or a step, and lines starting with a single `#` are optional code that runs
   once the `#` is removed.
   * `nowcast.R`: loads the settings and data, then makes the nowcast, a figure
     comparing the current season's weekly counts and nowcasts with past seasons, and a
     flipbook of recent nowcasts compared with their eventual totals.
   * `descriptive_figures.R`: makes seasonality, day-of-week, and reporting-delay figures.
     After the season, it also shows how reporting delays shifted during that season.
   * `parameter_sweep.R`: compares 20 combinations of two model settings to help you
     choose. The sweep takes several hours, and later runs reuse the saved results
     (`parameter_sweep.rds`). You can skip the sweep, because our chosen settings are
     already in the configuration.
   * `evaluation.R`: evaluates the 2023–2025 and 2026 seasons' nowcasts. After the 2026
     season, the script also splits each nowcast's error into sources, such as late reports
     and changes in reporting delays. The script compares the season's reporting delays and
     nowcast accuracy with the earlier seasons and makes a post-season flipbook. The first run takes an hour or more and saves the past
     nowcasts to `past_nowcasts.rds`. Later runs reuse the file unless the data, settings,
     code, or baselinenowcast version change. The file also records each as-of date on which the model could not make a nowcast,
     and the number of retrospective nowcasts behind each date's prediction intervals. A
     retrospective nowcast uses only the cases reported by one of the days just before the
     as-of date. The width of the prediction intervals is set from the differences between
     the retrospective nowcasts and the cases reported by the as-of date.

By default, the scripts nowcast as of July 14, 2026, the date used in the manuscript, using
only reports received by then. To nowcast as of another date in our data, set
`asof` in the configuration to a date from April 20, 2023 (the first date with
enough past data for the settings) to August 31, 2026. For daily nowcasts on
current data, see [Real-time daily nowcasting](#real-time-daily-nowcasting-nowcastr).

## Using your own data
Most settings in the configuration (`CFG`, at the top of `nowcast.R`) were chosen from
our data. To choose your own, work through the stages below in order. Each stage uses the
settings from earlier stages. After changing a setting, run the `CFG` block again.

### Load your data (`nowcast.R`)
* Start your data a few months before your earliest past season, because each nowcast
  uses the preceding weeks of data.
* Format your daily counts with the same three columns as ours (see [Data](#data)). Point
  `data_file` to the CSV file, or set `data_file = NULL` to use a data frame named `dt_cyc`
  already in the R session. Every row's `report_date` must be on or after its
  `reference_date`.
* Set `record_start`, `record_end`, and `reports_through` to the first and last
  reference dates and the last report date your data cover.
* Set `disease`, `jurisdiction`, and `reference_label` (the name of your reference date,
  for example "diagnosis date") for the figure text.

Load the data in `nowcast.R` and check the printed case count and dates.

### Choose settings by judgment (`nowcast.R`)
* `pi_levels`: the two prediction interval levels to report, as proportions (for example,
  `c(0.50, 0.80)` for 50% and 80%).
* `draws`: the number of values the model simulates for each nowcast (for example,
  1,000). The nowcast is the median of these values, and the prediction intervals are
  their percentiles. More draws make the median and percentiles more stable but take
  longer.
* `seed`: makes reruns give the same simulated values.

### Describe your data (`descriptive_figures.R`)
* `season_months`: the first and last months of the season, such as `c(5L, 8L)` for May
  through August. Some diseases have a standard surveillance season, such as October
  through mid-May for influenza in the United States. Otherwise, the seasonality figure (`f1`) shows weekly counts across all years
  of your data to help you decide. A season may cross the new year, as `c(10L, 5L)`
  does, and each season is then named by its starting year. For a disease without a
  seasonal pattern, set `season_months = NULL`. Every date is then in season, and seasons
  are calendar years.
* `past_years`: the past seasons used to choose the model settings.
* `max_delay`: the delay by which 99% of cases in the past seasons were reported, from
  the reporting-completeness curve (`f3`, the `delay_days` value in the 0.99 row of
  `f3$thresholds`). The nowcast estimates the cases reported within `max_delay` days of
  their reference date.

### Choose the model settings (`parameter_sweep.R`)
`scale_factor` sets how much past data each nowcast uses, as a multiple of `max_delay`,
and `prop_delay` sets the proportion of that past data, the most recent dates, used to estimate
the reporting delay. Each remaining date adds one retrospective nowcast, and the
retrospective nowcasts set how wide the prediction intervals are. The sweep
compares 20 combinations on the past seasons. In `fig_select` and `tab_settings`, look for
combinations whose `Mean WIS` (the [weighted interval score](#glossary), a measure of
nowcast error) is low and whose `50% PI coverage (%)` and `80% PI coverage (%)` columns
are near 50 and 80. Then set `scale_factor` and `prop_delay` in `CFG`.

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
  by horizon, with the score split into prediction interval width (dispersion),
  over-prediction, and under-prediction.
* `fig_runday`: accuracy by the day of the week the nowcast is run, to show which run
  days, if any, to avoid.

### Real-time daily nowcasting (`nowcast.R`)
Under "Routine run" in `CFG`, set `asof`, `record_end`, and `reports_through` to `NULL`.
Then run `nowcast.R` daily during the season. Each run nowcasts as of yesterday,
using the reports received through yesterday.

### After the season (`evaluation.R`)
Set `eventual_days_final` to the delay by which nearly all of the season's cases were
reported, such as the `delay_days` value in the 0.99 row of `f3_ps$thresholds`
(Step 5 of `descriptive_figures.R`). The delay must be at least `max_delay`, and the eventual totals
then include reports that arrive after `max_delay`. To evaluate the season's last 7-day
periods, `reports_through` must be at least `eventual_days_final`
days after `record_end`. Then run `evaluation.R` to compare the season's nowcasts with
their eventual totals.

### Before the next season
Set `current_year` to the next season. Then repeat the stages from
[Load your data](#load-your-data-nowcastr) through
[Check performance on past seasons](#check-performance-on-past-seasons-evaluationr).

## Glossary
* **7-day total:** cases with reference dates in the 7 days ending on a given date.
* **As-of date:** the last report date used, and the last day of the most recent
  7-day period in the nowcast.
* **Coverage:** how often a prediction interval contains the eventual total.
* **Eventual total:** a 7-day total that includes cases reported within `max_delay` days of
  the reference date (provisional, used to choose and check the settings) or
  `eventual_days_final` days (final, used to evaluate nowcasts after a season ends).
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
  from the start of the year, used for some figures. Week 1 is the first week with at
  least four days in the new year. A 7-day period is assigned to the week of the year that
  contains its Wednesday. To use another week definition, adapt `.mmwr_week()` and
  `.mmwr_week_ending()`.
* **Weighted interval score (WIS):** nowcast error, in cases, computed from 23 quantiles
  of the simulated 7-day totals. Lower is better. Each prediction interval formed by the
  quantiles is scored by its width, plus a penalty that grows with how far the eventual
  total falls outside the prediction interval. WIS is a weighted average of these scores
  and the distance from the median to the eventual total. WIS is the sum of
  prediction interval width (dispersion), over-prediction, and under-prediction.

## License
This project is licensed under the Apache License, Version 2.0. See the [LICENSE](LICENSE)
file for details.

## Contact us
You can open an issue on this repository, and we'll follow up as soon as we can.
You can also email the manuscript's corresponding author
(sgreene4@health.nyc.gov).

## Communications disclaimer
With regard to GitHub platform communications, staff from the NYC Health Department
are authorized to answer specific questions of a technical nature with regard to this
repository. Staff may not disclose private or sensitive data.
