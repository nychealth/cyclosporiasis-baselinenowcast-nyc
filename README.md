# Evaluating and communicating baseline nowcasting methods applied to cyclosporiasis case counts

Code and aggregated data to nowcast cyclosporiasis cases in New York City (NYC) using the
[baselinenowcast](https://CRAN.R-project.org/package=baselinenowcast) R package.
This repository accompanies a manuscript (in preparation).

<img width="1317" height="465" alt="image" src="https://github.com/user-attachments/assets/ac17ba4e-c60e-4a82-926c-9056375ed21d" />

## Requirements
We used R 4.3.2 and the package versions below. To reproduce our results exactly,
install `baselinenowcast` 0.2.0 and `scoringutils` 2.3.0.
```r
install.packages(c("data.table", "ggplot2", "remotes"))         # we used data.table 1.18.6.1 and ggplot2 4.0.3
remotes::install_version("baselinenowcast", version = "0.2.0")
remotes::install_version("scoringutils", version = "2.3.0")
install.packages("gifski")   # optional, for the animated flipbook (we used 1.32.0.2)
```

## Reproducing the analysis
1. Download this repository (Code → Download ZIP) and unzip it, or clone the repository (`git clone https://github.com/nychealth/cyclosporiasis-baselinenowcast-nyc.git`)
2. Set the folder as R's working directory (in RStudio: Session → Set Working
   Directory → Choose Directory).
3. Install the packages listed under Requirements. <!-- Noting this doesn't load them, need calls to `library({package})`. I have added these in `cyc_nowcast.R` --> 
4. Run `cyc_nowcast.R`. It sets the configuration, loads the data, and produces the
   nowcast, the seasonal figure, and the performance flipbook.
   <!-- This assumes you have data in `data/` but the current GitHub repo doesn't include the data. That is fine for now, but we will want to either add the data if we are making the data public or make clear in the README that this won't run because we aren't able to make the data public. --> 
5. Run the other scripts in this order:
   * `cyc_descriptive_figures.R`: seasonality, day-of-week, and reporting-delay figures.
   * `cyc_parameter_sweep.R`: compares 20 parameter settings. This can take several
     hours, so we recommend running it overnight. It saves its results to
     `sweep_grid_draws.rds`. If that file exists, the script loads it instead of
     re-running. The chosen setting is already in the configuration, so you can skip
     this script.
   * `cyc_evaluation.R`: evaluates the chosen setting on the 2023–2025 seasons and
     compares 2026 with them. The first run can take an hour or more. It saves its
     results to `cyc_fit_cache.rds`, and later runs reuse them unless the data,
     settings, or code change.

Within each script, run everything above the `RUN` line once, then run the steps in
order. Figures and tables appear in the R session. To save a figure, use the
commented-out save line under it.

By default, the scripts nowcast as of July 14, 2026, the date used in the manuscript,
using only reports received by then. To nowcast as of another date, change `asof` in the
configuration (`NULL` means yesterday). The random draws are seeded, so reruns give
the same results.

## Data
`data/cyc_counts_nyc.csv` contains aggregated counts of NYC cyclosporiasis cases, one
row per pair of dates:
* `reference_date`: diagnosis date (date the specimen that tested positive was collected)
* `report_date`: date the first positive laboratory result was received
* `count`: number of NYC residents with that diagnosis date and report date

Dates are in YYYY-MM-DD format (e.g. 2023-01-02). Opening and re-saving the file in Excel
can change them to another format, which the scripts will not read.

The counts were aggregated from the NYC Health Department's case surveillance data. The
file covers diagnosis dates from January 1, 2023 to August 31, 2026, as extracted on
October 1, 2026. To run the scripts on another file in the same format, change
`data_file` in the configuration.

## Glossary
* **Reporting delay:** days from diagnosis to report.
* **As-of date:** the last day whose reports are used.
* **7-day total:** cases diagnosed in the 7 days ending on a given date.
* **Horizon:** days between the end of a 7-day period and the as-of date: 0 (same week),
  7 (1 week prior), 14, or 21.
* **Eventual total:** a 7-day total that counts cases reported within 22 days of
  diagnosis (provisional, used during the season) or 30 days (final, used after it).
  Nowcasts are scored against it.
* **Prediction interval (PI):** the range covering 50% or 80% of the nowcast's simulated values.
* **WIS (weighted interval score):** a score for a nowcast's prediction intervals that
  rewards narrow intervals and penalizes intervals that miss the eventual total. Lower
  is better.
* **MMWR week:** the standard Sunday–Saturday epidemiological week.
* **In season:** May through August.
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
