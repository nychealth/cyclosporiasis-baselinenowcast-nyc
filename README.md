# Evaluating and communicating baseline nowcasting methods applied to cyclosporiasis case counts in New York City.

Code and aggregated data to nowcast cyclosporiasis cases in New York City (NYC) using the
[baselinenowcast](https://CRAN.R-project.org/package=baselinenowcast) R package.
This repository accompanies a manuscript (in preparation).

<img width="708" height="278" alt="image" src="https://github.com/user-attachments/assets/d5ade21d-1eaa-417a-bcde-f4e7597b70cb" />


## Requirements
You will need the following installed:
* [R](https://www.r-project.org/) (version 4.3 or later)
* The [renv](https://rstudio.github.io/renv/) R package (to restore the exact
  package versions used here)

All other R package dependencies (`baselinenowcast`, `data.table`, `ggplot2`,
`scoringutils`, `officer`) and their exact versions are recorded in `renv.lock`
and installed by `renv::restore()` (below).

## Reproducing the analysis
* Download this repository (Code → Download ZIP, or clone it).
* Open the project in R and restore the recorded package versions:

```r
renv::restore()
```

* Run the analysis scripts (see Repository structure). Start with
  `cyc_nowcast_pipeline.R`, which builds the backtest fit, produces the nowcast,
  and runs the validation. A `set.seed()` at the top fixes the random draws so
  results reproduce exactly. The fit cache (`cyc_fit_cache.rds`) is built
  automatically on first run.

## Repository structure
* `data/cyc_counts_nyc.csv` — aggregated case counts (see Data)
* `cyc_nowcast_pipeline.R` — reporting-triangle nowcast, validation, and figures
* `cyc_sweep_scale.R` — parameter selection (delay-window sweep)
* `cyc_eda_figures.R` — exploratory data analysis figures

## Data
`data/cyc_counts_nyc.csv` — aggregated NYC cyclosporiasis case counts.
One row per `(reference_date, report_date)` pair:
* `reference_date` — diagnosis date (date the specimen that tested positive was collected from the patient), 1/1/23–8/31/26
* `report_date` — date the first positive laboratory result was received, 1/1/23–9/30/26
* `count` — Number of NYC residents with that diagnosis and report date

These counts are a point-in-time snapshot as of **data as of YYYY-MM-DD**.

## Contact us
You can comment on issues and we'll follow up as soon as we can.
Alternatively, you can contact the manuscript's corresponding author (sgreene4@health.nyc.gov).

## Communications disclaimer
With regard to GitHub platform communications, staff from the NYC Health Department
are authorized to answer specific questions of a technical nature with regard to this repository.
Staff may not disclose private or sensitive data.
