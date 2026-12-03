# The configuration for the Germany COVID-19 example. It replaces the whole
# `CFG <- list(...)` block at the top of nowcast.R. Settings marked "as in nowcast.R" keep
# the repository's values. See nowcast.R for what each setting does.
CFG <- list(
  ## ---- Each run ----
  data_file       = "examples/germany_covid19_hosp/germany_covid19_hosp_counts.csv",
  record_start    = as.Date("2021-04-06"),
  ## The nowcast as of November 15, 2021, during the November surge.
  asof            = as.Date("2021-11-15"),
  record_end      = as.Date("2021-12-01"),
  reports_through = as.Date("2021-12-01"),

  ## ---- The data ----
  disease         = "COVID-19 hospitalization",
  jurisdiction    = "Germany",
  reference_label = "positive test date",

  ## ---- Seasons ----
  ## The data cover less than one year. A 12-month season from October to September, named
  ## by the year it starts, splits them into a past season (2020: April to September 2021)
  ## to check the settings, and a current season (2021: October 1 to December 1, 2021) to
  ## evaluate. This is a device to test the pipeline, not a recommendation for COVID-19.
  season_months = c(10L, 9L),
  past_years    = 2020L,
  current_year  = 2021L,

  ## ---- Publishing ----
  min_obs_nowcast = 5L,              # as in nowcast.R
  pi_levels       = c(0.50, 0.80),   # as in nowcast.R

  ## ---- Method ----
  ## The delay by which 99% of past-season cases were reported (f3$thresholds,
  ## descriptive_figures.R). The source data stop at a delay of 40 days, so this may be
  ## an underestimate.
  max_delay    = 36L,
  ## baselinenowcast's defaults. The parameter sweep was not run. With scale_factor = 5,
  ## the first as-of date with enough past data would fall in late September, leaving
  ## almost no past season to evaluate.
  scale_factor = 3,
  prop_delay   = 0.5,
  draws        = 1000L,   # as in nowcast.R
  seed         = 1L,      # as in nowcast.R

  ## ---- Evaluation ----
  ## Every report the data hold (delays up to 40 days).
  eventual_days_final = 40L,
  review_weekday = 2L,    # as in nowcast.R

  ## ---- Figures ---- (as in nowcast.R)
  fig_max_width  = 6.5,
  fig_max_px     = 1200L,
  fig_dpi        = 300L,
  fig_font_size  = 13,
  fig_print_font = 11
)
