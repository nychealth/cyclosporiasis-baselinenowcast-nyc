# =============================================================================
# Runs the pipeline end to end on an example dataset that ships with baselinenowcast:
# `germany_covid19_hosp`, daily COVID-19 hospitalisations in Germany (all ages) by date
# of positive test (reference date) and report date, April 6 to December 1, 2021.
#
# It follows the stages in the README's "Using your own data" section, with the settings
# changed for these data, and calls the same functions as the steps below the RUN line in
# nowcast.R, descriptive_figures.R, and evaluation.R. Figures and tables are written to
# this folder. The repository's own data, settings, and cache (past_nowcasts.rds) are not
# touched.
#
# Run from the repository root:
#   Rscript examples/germany_covid19_hosp/run_example.R
# The past-nowcast rebuild (Step 4) makes one model call per as-of date and takes several
# minutes.
# =============================================================================

out_dir <- file.path("examples", "germany_covid19_hosp")
if (!file.exists("nowcast.R") || !dir.exists(out_dir))
  stop("Run this script from the repository root.")
out <- function(f) file.path(out_dir, f)

# Loads the part of a pipeline script above its RUN line (settings and functions).
source_setup <- function(path) {
  s   <- readLines(path, warn = FALSE)
  cut <- grep("^# RUN  --", s)[1]
  eval(parse(text = s[seq_len(cut - 1L)]), envir = globalenv())
}

# ---- Load the functions, then replace the cyclosporiasis settings ---------------------
source_setup("nowcast.R")

# One national all-ages series. The counts are already aggregated by reference and report
# date, as the pipeline expects. The delay column is dropped. The source data stop at a
# delay of 40 days.
dt_cyc <- as.data.table(baselinenowcast::germany_covid19_hosp)[
  location == "DE" & age_group == "00+", .(reference_date, report_date, count)]

CFG <- modifyList(CFG, list(
  data_file       = NULL,                      # use dt_cyc from the session
  record_start    = as.Date("2021-04-06"),
  record_end      = as.Date("2021-12-01"),
  reports_through = as.Date("2021-12-01"),
  ## The current nowcast is made during the November 2021 surge.
  asof            = as.Date("2021-11-15"),
  disease         = "COVID-19 hospitalization",
  jurisdiction    = "Germany",
  reference_label = "positive test date",
  ## The data cover less than one year. A 12-month season running October to September,
  ## named by the year it starts, splits them into a "past" season (2020: April to
  ## September 2021) to check the settings, and a "current" season (2021: October to
  ## December 1, 2021) to evaluate. This is a device for testing the pipeline, not a
  ## recommendation for COVID-19.
  season_months   = c(10L, 9L),
  past_years      = 2020L,
  current_year    = 2021L,
  ## Placeholder. Step 2 replaces it with the delay by which 99% of past-season cases were
  ## reported.
  max_delay       = 30L,
  ## baselinenowcast's defaults. The parameter sweep (several hours) was not run. With the
  ## cyclosporiasis scale_factor of 5, the first as-of date with enough past data would
  ## fall in late September, leaving almost no past season to evaluate.
  scale_factor    = 3,
  prop_delay      = 0.5,
  ## Every report the data hold (delays up to 40 days).
  eventual_days_final = 40L
))

# ---- Step 1: load the data (nowcast.R, Step 1) -------------------------------------
dt_cyc <- .check_counts(dt_cyc)
.check_cutoffs(dt_cyc, CFG)
message("Germany data: ", format(sum(dt_cyc$count), big.mark = ","), " hospitalizations, ",
        .us_date(min(dt_cyc$reference_date)), " to ", .us_date(max(dt_cyc$reference_date)), ".")

# ---- Step 2: describe the data and choose max_delay (descriptive_figures.R) ----------
source_setup("descriptive_figures.R")   # builds CFG_EDA from CFG
d  <- prep_cyc(dt_cyc, CFG_EDA)
f1 <- fig_seasonality(d, CFG_EDA)
f2 <- fig_dow(d, CFG_EDA)
f3 <- fig_completeness(d, CFG_EDA)
print(f3$thresholds)
save_cyc_fig(out("seasonality.png"), f1$plot, width = 6.5, height = 3.4)
save_cyc_fig(out("day_of_week.png"), f2$plot, width = 6.5, height = 2.8, max_px = Inf)
save_cyc_fig(out("completeness_by_delay.png"), f3$plot, width = 5, height = 3.2)

thr <- as.data.table(f3$thresholds)
CFG$max_delay <- as.integer(thr[which.min(abs(thr[[1]] - 0.99)), delay_days])
message("max_delay set to ", CFG$max_delay, " days, the 99% completeness delay.")

# ---- Step 3: the current nowcast and flipbook (nowcast.R, Steps 2 to 4) --------------
asof_now <- cyc_asof(CFG)
bins <- cyc_weekly_bins(dt_cyc, CFG, asof = asof_now)
print(bins)
fig <- plot_cyc_seasonal(dt_cyc, CFG, bins, asof = asof_now)
print_caption(fig)
save_cyc_fig(out("seasonal_nowcast.png"), fig$plot, width = 6.5, height = 4.6)
fwrite(bins, out("nowcast_bins.csv"))

fb <- make_cyc_flipbook(dt_cyc, CFG)
print_caption(fb)
save_cyc_fig(out("flipbook_grid.png"), fb$plot, width = 6.5, height = 6)

# ---- Step 4: evaluate (evaluation.R, Steps 1 to 3) ------------------------------------
source_setup("evaluation.R")
fit <- get_cyc_fit(dt_cyc, CFG, cache_file = out("past_nowcasts_germany.rds"))
print(nowcast_status_table(fit))

val_past <- validate_cyc(fit$history, CFG, years = CFG$past_years, season_only = TRUE,
                         dropped = fit$dropped_asof)
print(.rounded(val_past$by_horizon))
print(reported_band_table(val_past), row.names = FALSE)
print(.rounded(run_day_table(val_past)), row.names = FALSE)
fwrite(.rounded(val_past$by_horizon), out("by_horizon_past.csv"))
fig_cov_wis <- plot_coverage_wis(val_past)
save_cyc_fig(out("coverage_wis_by_horizon.png"), fig_cov_wis$plot, width = 6.5, height = 6.5)

val_cur <- validate_cyc(fit$history, CFG, years = CFG$current_year, season_only = TRUE,
                        dropped = fit$dropped_asof)
print(.rounded(val_cur$by_horizon))
fwrite(.rounded(val_cur$by_horizon), out("by_horizon_current.csv"))

val_all <- validate_cyc(fit$history, CFG, years = c(CFG$past_years, CFG$current_year),
                        season_only = TRUE, standard = "final", dropped = fit$dropped_asof)
fig_review <- plot_season_review(dt_cyc, val_all, CFG)
save_cyc_fig(out("season_review.png"), fig_review$plot, width = 6.5, height = 5.5)

parts <- error_parts(dt_cyc, val_all, CFG)
print(parts[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 1) else v)], nrows = 200)
fig_parts <- plot_error_parts(parts, CFG)
save_cyc_fig(out("error_parts.png"), fig_parts$plot, width = 6.5, height = 7)

# The schematic for the same-week nowcast with the largest absolute error.
worst <- parts[horizon == 0L][which.max(abs(error))]
fig_schem <- plot_error_schematic(parts, worst$period, horizon = 0L)
print_caption(fig_schem)
save_cyc_fig(out("error_schematic.png"), fig_schem$plot, width = 6.5, height = 4.6)

message("Done. Outputs are in ", out_dir, ".")
