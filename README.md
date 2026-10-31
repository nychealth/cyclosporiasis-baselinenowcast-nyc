# Baseline Nowcasting to Monitor Cyclosporiasis in New York City, 2026

Code and aggregated data to nowcast cyclosporiasis cases in New York City (NYC) using the
[baselinenowcast](https://CRAN.R-project.org/package=baselinenowcast) R package.
This repository accompanies the manuscript of the same name (in preparation).

[screenshot]

The scripts take daily case counts by reference date and report date and can be used to:
* nowcast a seasonal disease's recent 7-day totals and their prediction intervals each
  day in season;
* choose settings from past seasons, including the months treated as in season, the
  maximum reporting delay, the amount of past data used for model training
  (`scale_factor`), and the share of it used to estimate the reporting delay
  (`prop_delay`);
* evaluate past nowcasts, rebuilt from the reports available on each past date and scored
  against the eventual totals.

The default script settings reproduce the manuscript's results and figures. To apply the
scripts to other data, see [Using your own data](#using-your-own-data).

## Requirements
We used R 4.3.2 and the package versions below. The scripts need `ggplot2` 4.0 or later.
```r
install.packages(c("data.table", "ggplot2", "patchwork", "remotes"))   # data.table 1.18.6.1, ggplot2 4.0.3, patchwork 1.3.2
remotes::install_version("baselinenowcast", version = "0.2.0")
remotes::install_version("scoringutils", version = "2.3.0")
install.packages("gifski")   # optional, for the animated flipbook (1.32.0.2)
```

## Reproducing the analysis
1. Download this repository (Code → Download ZIP, then unzip it) or clone it with Git.
2. Set the repository folder as R's working directory (in RStudio: Session → Set Working
   Directory → Choose Directory).
3. Install the packages listed under Requirements.
4. Run `nowcast.R`. It loads the settings and data and produces the current nowcast, the
   seasonal figure, and a flipbook of recent past nowcasts against their eventual totals.
5. Run the other scripts in this order:
   * `descriptive_figures.R`: seasonality, day-of-week, and reporting-delay figures.
   * `parameter_sweep.R`: compares 20 combinations of `scale_factor` and `prop_delay`.
     It takes several hours, so run it overnight. It saves its results to
     `parameter_sweep.rds` and loads that file on later runs. You can skip this script,
     since the chosen setting is already in the configuration.
   * `evaluation.R`: evaluates the chosen setting on the 2023–2025 seasons,
     compares 2026 with them, and shows each week's 2026 nowcast against the final
     totals (the post-season flipbook). The first run can take an hour or more. It
     saves its results to `past_nowcasts.rds`, and later runs reuse them unless the
     data, settings, code, or baselinenowcast version change.

Within each script, run everything above the `RUN` line once, then run the steps in
order.

By default, the scripts nowcast as of July 14, 2026, the date used in the manuscript,
using only reports received by then. To nowcast as of another date in our data, set
`asof` in the configuration to a date from June 10, 2023, the first with a full training
history, through August 31, 2026. For routine runs on
current data, set `asof`, `record_end`, and `reports_through` to `NULL` (the commented
lines under "Routine run" in the configuration). `asof = NULL` means yesterday.

## Data
`cyc_counts_nyc.csv` contains aggregated counts of NYC cyclosporiasis cases, one
row per pair of dates:
* `reference_date`: diagnosis date (date the specimen that tested positive was collected)
* `report_date`: date the first positive laboratory result was received
* `count`: number of NYC residents with that diagnosis date and report date

Dates are in YYYY-MM-DD format (for example, 2023-01-02). Re-saving the file in Excel
can change the date format, and the scripts will then reject it.

The counts were aggregated from the NYC Health Department's case surveillance data. The
file covers diagnosis dates from January 1, 2023 to August 31, 2026, and reports received
through September 30, 2026 (extracted October 1, 2026).

## Using your own data
Most settings in the configuration were chosen from our data. Choose your own in this
order, rerunning each step after changing the settings it informs:
1. **Your data.** Point `data_file` to your own file of daily counts, or set
   `data_file = NULL` and create `dt_cyc` in the R session before running `nowcast.R`.
   `dt_cyc` is a data frame with the same three columns as the CSV. Set `record_start`, `record_end`, and
   `reports_through` to the first and last diagnosis dates and the last report date your
   data cover. For data that run through yesterday, set `record_end` and
   `reports_through` to `NULL`. Set `disease` and `jurisdiction` for the figure titles
   ("`disease` cases among `jurisdiction` residents").
2. **Seasons.** Set `train_years` to the complete seasons used to choose settings. Set
   `holdout_year` to a season held out to test them, usually the current one.
   `evaluation.R` scores it after the season ends.
3. **Descriptive figures** (`descriptive_figures.R`):
   * `season_months`: from the seasonality figure (`f1`, Step 2), the months when weekly
     counts are high enough to model. A season may cross the new year. For example,
     `c(10L, 3L)` runs from October through March, and seasons are then named by the
     year they start (`train_years` and `holdout_year` use that year).
   * `max_delay`: from the reporting-completeness curve (`f3`, Step 4), the delay by which
     99% of cases have been reported (the 0.99 row of `f3$thresholds`). Later reports are
     not modeled.
4. **Parameter sweep** (`parameter_sweep.R`): `scale_factor` and `prop_delay`. Choose the
   combination with the lowest weighted interval score whose prediction interval coverage
   stays near its target (`fig_select`, Step 4, and `tab_settings`, Step 5).
5. **Evaluation** (`evaluation.R`):
   * `min_obs_nowcast` (Step 2): the number of reported cases below which the same-week
     nowcast is withheld. Choose the smallest count at which the nowcast is closer to the
     eventual total than the reported count (`reported_band_table(val_tr)`).
   * `eventual_days_final`: a delay at least as long as `max_delay`, read from the
     evaluated season's own completeness curve after the season ends (`f3_ps` in
     `descriptive_figures.R`, Step 4), not the training seasons' curve that sets
     `max_delay`. Choose a delay by which nearly all of that season's cases were reported,
     such as its 99% delay (`f3_ps$thresholds`). Post-season scores then count the very
     late reports, which the model omits. To score a season's last periods,
     `reports_through` must be at least this many days after `record_end`.

Set the rest by judgment:
* `pi_levels`: the prediction interval levels to report.
* `draws`: the number of simulated values per nowcast. More draws reduce simulation noise
  in the prediction intervals but take longer.
* `seed`: fixes the random draws, so reruns give the same results.

## Glossary
* **Reporting delay:** days from diagnosis to report.
* **As-of date:** the last day whose reports are used, and the last day of the most recent
  7-day period nowcast.
* **7-day total:** cases diagnosed in the 7 days ending on a given date.
* **Horizon:** days between the end of a 7-day period and the as-of date, in steps of 7:
  0 (same week), 7 (1 week prior), and so on up to `max_delay` (0 to 21 days with our
  settings).
* **Eventual total:** a 7-day total that counts cases reported within `max_delay` days of
  diagnosis (provisional, used during the season) or `eventual_days_final` days
  (final, used after it), 22 and 30 days with our settings. Nowcasts are scored against it.
* **Prediction interval (PI):** the central range of the nowcast's simulated 7-day totals,
  with the same share of them above and below. An 80% PI runs from the 10th to the 90th
  percentile and should contain the eventual total about 80% of the time (`pi_levels`: 50%
  and 80% with our settings).
* **WIS (weighted interval score):** a score of the nowcast's whole predictive
  distribution, in cases, computed from 23 quantiles of the simulated 7-day totals. Wide
  prediction intervals raise the score, and so do eventual totals that fall outside them.
  A total far outside raises it more than one just outside. Lower is better. It splits
  into dispersion (interval width), over-prediction, and under-prediction.
* **Week of the year:** the standard Sunday–Saturday epidemiological (MMWR) week, numbered
  from the start of the year. The weekly figures use these weeks. To use another week
  definition, adapt `.mmwr_week()`, `.mmwr_year()`, and `.mmwr_week_ending()`.
* **In season:** May through August (`season_months` in the configuration). The evaluation
  uses only nowcasts made in these months and 7-day periods that end in them.
* **Training and holdout seasons:** we chose the parameters using 2023–2025 and
  evaluated them on 2026.

## License
This project is licensed under the Apache License, Version 2.0. See the [LICENSE](LICENSE) file for details.

## Contact us
You can open an issue on this repository, and we'll follow up as soon as we can.
Alternatively, you can contact the manuscript's corresponding author (sgreene4@health.nyc.gov).

## Communications disclaimer
With regard to GitHub platform communications, staff from the NYC Health Department
are authorized to answer specific questions of a technical nature with regard to this repository.
Staff may not disclose private or sensitive data.
