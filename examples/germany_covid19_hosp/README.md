# Example: COVID-19 hospitalisations in Germany

A test of the pipeline on data other than the NYC cyclosporiasis counts, using
`germany_covid19_hosp` from baselinenowcast 0.2.0: daily COVID-19 hospitalisations in
Germany (all ages), by date of positive test and report date, from April 6 to December 1,
2021 (112,629 hospitalisations, delays up to 40 days).

Run from the repository root (about 3 minutes):

```sh
Rscript examples/germany_covid19_hosp/run_example.R
```

The script loads the functions from `nowcast.R`, `descriptive_figures.R` and
`evaluation.R` (everything above each `RUN` line). It then changes `CFG` for these data and
calls the same functions as the steps below the `RUN` lines. It writes its figures, tables
and cache (`past_nowcasts_germany.rds`, not committed) to this folder. It does not touch
the repository's own data, settings or `past_nowcasts.rds`.

## Settings

| Setting | Value | Why |
|---|---|---|
| `season_months` | `c(10L, 9L)` | The data cover less than a year. A 12-month season running October to September splits them into a "past" season (2020, April to September 2021) and a "current" season (2021, October 1 to December 1, 2021). This is only a way to exercise the past/current split. |
| `max_delay` | 36 | The 99% completeness delay from `fig_completeness()`, set by the script. This is likely an underestimate, because the source data stop at a delay of 40 days. |
| `scale_factor`, `prop_delay` | 3, 0.5 | baselinenowcast's defaults. The parameter sweep was not run. With `scale_factor = 5`, the first as-of date with enough past data would fall in late September. |
| `eventual_days_final` | 40 | Every report the data hold. |
| `asof` | 2021-11-15 | During the November 2021 surge. |

## Results

Every step ran without errors: the descriptive figures, the current nowcast and flipbook,
the past-nowcast rebuild (133 as-of dates, none dropped), validation, the season review,
error parts and the new error schematic.

**Nowcast as of November 15, 2021** (`seasonal_nowcast.png`): for the week ending November
15, 3,869 hospitalisations had been reported. The nowcast is 6,363 (50% PI 6,093–6,635; 80% PI
5,897–6,912).

**Past season** (`by_horizon_past.csv`, `coverage_wis_by_horizon.png`):

| Horizon (days) | n | 50% PI coverage | 80% PI coverage | Reported by as-of date |
|---|---|---|---|---|
| 0 | 76 | 45% | 67% | 53% |
| 7 | 83 | 34% | 63% | 82% |
| 14 | 90 | 27% | 52% | 94% |
| 21 | 97 | 29% | 46% | 97% |

The prediction intervals are too narrow at every horizon below 35 days. They are narrower
still in the October–November growth phase (`by_horizon_current.csv`: 29% and 52% at
horizon 0, and 19% and 19% at 7 days). Same-week nowcasts are much closer to the eventual
total than the reported count is (mean absolute error 201 vs 988), and they are too low on
average (mean error −138). Weekday runs score worse than weekend runs (mean WIS 158 vs
82), with Tuesday the worst. These settings are untuned defaults, so the poor coverage
reflects the settings, not the pipeline.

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
4. **Only three current-season periods have final eventual totals** for `error_parts()`,
   because the data end 40 days after the last of them. This is expected from the data's
   range, not a bug.
