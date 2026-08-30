# Evaluating and communicating baseline nowcasting methods applied to cyclosporiasis case counts

Code and aggregated data to nowcast cyclosporiasis cases in New York City (NYC) using the
[baselinenowcast](https://CRAN.R-project.org/package=baselinenowcast) R package.
This repository accompanies a manuscript (in preparation).

<img width="708" height="278" alt="image" src="https://github.com/user-attachments/assets/d5ade21d-1eaa-417a-bcde-f4e7597b70cb" />


## Requirements
* [R](https://www.r-project.org/) (version 4.3 or later)
* R packages: `baselinenowcast`, `data.table`, `ggplot2`, `scoringutils`, `gifski`
 
## Reproducing the analysis
* Download this repository (Code → Download ZIP, or clone it).
* Install the required packages (see Requirements).
* Run the analysis scripts (see Repository structure). Start with
  `cyc_nowcast_pipeline.R`, which builds the backtest fit, produces the nowcast,
  and runs the validation. A `set.seed()` at the top fixes the random draws so
  results reproduce exactly. The fit cache (`cyc_fit_cache.rds`) is built
  automatically on first run.

## Session information
The published results were produced under the following R and package versions:

```
R version 4.3.2 (2023-10-31)
baselinenowcast  0.2.0
data.table       1.18.4
ggplot2          4.0.3
scoringutils     2.2.0
gifski           1.32.0.2
```

## Repository structure
* `data/cyc_counts_nyc.csv` — aggregated case counts (see Data)
* `cyc_nowcast_pipeline.R` — reporting-triangle nowcast, validation, and figures
* `cyc_sweep_scale.R` — parameter selection (delay-window sweep)
* `cyc_eda_figures.R` — exploratory data analysis figures

## Data
`data/cyc_counts_nyc.csv` — aggregated NYC cyclosporiasis case counts.
One row per `(reference_date, report_date)` pair:
* `reference_date` — diagnosis date (date the specimen that tested positive was collected from the patient), 2023-01-01 to 2026-08-31
* `report_date` — date the first positive laboratory result was received, 2023-01-01 to 2026-09-30
* `count` — number of NYC residents with that diagnosis and report date

These counts are a point-in-time snapshot as of 2026-10-01.

## License
This project is licensed under the Apache License, Version 2.0. See the [LICENSE](LICENSE) file for details.

## Contact us
You can comment on issues and we'll follow up as soon as we can.
Alternatively, you can contact the manuscript's corresponding author (sgreene4@health.nyc.gov).

## Communications disclaimer
With regard to GitHub platform communications, staff from the NYC Health Department
are authorized to answer specific questions of a technical nature with regard to this repository.
Staff may not disclose private or sensitive data.
