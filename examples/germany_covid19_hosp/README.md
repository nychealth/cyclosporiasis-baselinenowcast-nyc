# Example: COVID-19 hospitalisations in Germany

A test of the pipeline on data other than the NYC cyclosporiasis counts, using
`germany_covid19_hosp` from baselinenowcast 0.2.0: daily COVID-19 hospitalisations in
Germany (all ages), by date of positive test and report date, from April 6 to December 1,
2021 (112,629 hospitalisations, delays up to 40 days).

Only the data and the configuration change. The scripts `nowcast.R`,
`descriptive_figures.R` and `evaluation.R` run as they are.

## Files

* `make_data.R` writes `germany_covid19_hosp_counts.csv` from the baselinenowcast
  dataset, with the three columns the pipeline reads (`reference_date`, `report_date`,
  `count`). It keeps only the national all-ages series.
* `config.R` holds the `CFG <- list(...)` block for these data.
* `outputs/` holds every figure the scripts save.

## How the outputs were made

1. Ran `Rscript examples/germany_covid19_hosp/make_data.R` from the repository root.
2. In `nowcast.R`, replaced the whole `CFG <- list(...)` block (the CONFIG section at the
   top) with the contents of `config.R`.
3. Removed the `#` from each optional `save_cyc_fig(...)` line, and from the
   `make_cyc_flipbook(...)` and `make_postseason_flipbook(...)` lines that save the
   flipbooks, as the main README describes for optional lines. No other line changed.
4. Ran `nowcast.R`, then `descriptive_figures.R`, then `evaluation.R`, each from top to
   bottom in one R session. It took about 4 minutes.

`parameter_sweep.R` was not run. The GIFs were not written, because gifski was not
installed. The flipbook grids were written.

`evaluation.R` saves its past nowcasts to `past_nowcasts.rds` in the working directory, so
run the example in a separate copy of the repository. In the main copy, the run would
overwrite the cyclosporiasis cache, which then takes over an hour to rebuild.

## Settings

| Setting | Value | Why |
|---|---|---|
| `season_months` | `c(10L, 9L)` | The data cover less than a year. A 12-month season running October to September splits them into a "past" season (2020, April to September 2021) and a "current" season (2021, October 1 to December 1, 2021). This is only a way to exercise the past/current split. |
| `max_delay` | 36 | The 99% completeness delay in `f3$thresholds` (`descriptive_figures.R`, `completeness_by_delay.png`). This is likely an underestimate, because the source data stop at a delay of 40 days. |
| `scale_factor`, `prop_delay` | 3, 0.5 | baselinenowcast's defaults. The parameter sweep was not run. With `scale_factor = 5`, the first as-of date with enough past data would fall in late September. |
| `eventual_days_final` | 40 | Every report the data hold. |
| `asof` | 2021-11-15 | During the November 2021 surge. |

Settings not in this table keep the values in `nowcast.R`.

## Results

Every step of the three scripts ran without errors. The past-nowcast rebuild covered 133
as-of dates, none dropped, each with all 54 retrospective nowcasts.

**Nowcast as of November 15, 2021** (`seasonal_nowcast.png`): for the week ending November
15, 3,869 hospitalisations had been reported. The nowcast is 6,363 (50% PI 6,093–6,635; 80% PI
5,897–6,912).

**Past season** (`coverage_wis_by_horizon.png`):

| Horizon (days) | n | 50% PI coverage | 80% PI coverage | Reported by as-of date |
|---|---|---|---|---|
| 0 | 76 | 45% | 67% | 53% |
| 7 | 83 | 34% | 63% | 82% |
| 14 | 90 | 27% | 52% | 94% |
| 21 | 97 | 29% | 46% | 97% |

The prediction intervals are too narrow at every horizon below 35 days. They are narrower
still in the October–November growth phase (29% and 52% at horizon 0, and 19% and 19% at 7
days). Same-week nowcasts are much closer to the eventual total than the reported count is
(mean absolute error 201 vs 988), and they are too low on average (mean error −138).
Weekday runs score worse than weekend runs (mean WIS 158 vs 82, `run_day.png`). These
settings are untuned defaults, so the poor coverage reflects the settings, not the
pipeline.

## Issues found in the pipeline

1. **`plot_error_schematic()` labels overlap** (`error_schematic.png`, the period ending
   October 19, 2021). The error label ("Error, the nowcast minus the final eventual total,
   M − T = +374") overlaps the "Reports on days 37–40" label and the dotted M line. "Point
   estimate, P = 3642" sits well above the P line. This happens when T − E is small and M −
   T is large compared with the column height.
2. **Hard-coded "cases among … residents" wording** in titles (for example, "COVID-19
   hospitalization cases among Germany residents"). Text that is not about cases or
   residents needs a setting.
3. **"target" labels collide with points** on the coverage panels of
   `coverage_wis_by_horizon.png` ("38%target").
4. **Unused legend entry with a warning**: when every as-of date has all its retrospective
   nowcasts, `nowcast_status.png` still lists "Fewer than 54", and ggplot2 warns "No shared
   levels found between `names(values)` of the manual scale and the data's colour values".
5. **Only three current-season periods have final eventual totals** for `error_parts()`,
   because the data end 40 days after the last of them. This is expected from the data's
   range, not a bug.

This example needs #10, which stops `evaluation.R` from hard-coding the error schematic's
period (August 4, 2026).
