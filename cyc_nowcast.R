# Load libraries
library(data.table)
library(ggplot2)
library(remotes)
library(baselinenowcast)
library(scoringutils)
library(gifski)
# =============================================================================
# Weekly nowcast of cyclosporiasis cases:
#   aggregated counts (reference_date, report_date, count)
#     -> daily baselinenowcast draws, summed within each draw to 7-day totals
#     -> recent weekly totals with prediction intervals, shown against prior years
#
# Each draw's seven daily values are added up before quantiles are taken. Summing
# within a draw keeps the delay uncertainty the seven days share in the weekly
# prediction interval.
#
# The settings here also serve cyc_evaluation.R, cyc_parameter_sweep.R, and
# cyc_descriptive_figures.R.
#
# Requires: data.table, ggplot2, baselinenowcast (gifski optional, for the flipbook
# GIF).
# =============================================================================

suppressWarnings(suppressMessages(library(data.table)))

# ---------------------------------------------------------------------------
# CONFIG
# ---------------------------------------------------------------------------
CFG <- list(
  # ---- Each run ----
  # To reproduce the brief:
  data_file = "cyc_counts_nyc.csv",
  asof      = as.Date("2026-07-14"),
  # Routine run on the server:
  # data_file = NULL,
  # asof      = NULL,
  # data_file is a CSV of aggregated counts (reference_date, report_date, count). NULL
  # uses the counts already in the session as `dt_cyc`.
  # asof is the last day whose reports are used (NULL = yesterday). A past date rebuilds
  # that day's nowcast from the records as they read now, and any later corrections are
  # treated as if known then. cyc_descriptive_figures.R also uses asof, where NULL means
  # all data.
  # cyc_evaluation.R saves its past nowcasts in a cache (cyc_fit_cache.rds) and rebuilds
  # them only when the data, settings, or code change. rebuild = TRUE forces a rebuild.
  rebuild = FALSE,

  # ---- Each season ----
  # Parameters are chosen on the training seasons and validated on the held-out
  # season. Advance both as seasons complete.
  train_years  = 2023:2025,
  holdout_year = 2026L,

  # ---- Publishing ----
  # Publishing floor. The same-week nowcast is withheld until at least this many cases
  # are reported, because scaling up a handful of cases is unreliable. 0 publishes all.
  min_obs_nowcast = 10L,
  # Prediction interval levels to show and evaluate, as c(inner, outer). Changing them
  # rebuilds the cache.
  pi_levels = c(0.50, 0.80),

  # ---- Method (changing max_delay, scale_factor, prop_delay, draws or seed rebuilds the cache) ----
  # The cyclosporiasis season in calendar months, inclusive (May 1 to August 31). Only
  # in-season weeks are evaluated and used to choose parameters.
  season_months = c(5L, 8L),
  max_delay     = 22L,      # days. Later reports are not modeled.
  # Training volume as a multiple of max_delay. Together with prop_delay it sets the
  # delay window to floor(scale_factor * max_delay * prop_delay) reference dates (77 at
  # 5 and 0.7).
  scale_factor = 5L,
  # Share of the training volume used to estimate the delay. The package uses the rest
  # to estimate uncertainty. Raising it extends the delay window further into the past.
  # Package default 0.5.
  prop_delay = 0.7,
  draws      = 1000L,
  seed       = 1L,          # draws for an as-of date use seed + date (NULL = unseeded)

  # ---- Evaluation (changing either rebuilds the cache) ----
  # A week's eventual total counts reports up to this many days after diagnosis. A week
  # is scored only once it is that old. The provisional total is available during the
  # season. The final total is used after the season and includes late reports beyond
  # max_delay, which the model does not see.
  # I see why there are two cut-offs for including final counts, to separate what 
  # the model got wrong and what the model couldn't have estimated because it was 
  # restricted, but I am not sure this distinction makes sense to use 22 days to choose
  # model specification parameters but 30 days to do the final evaluation. 
  # I would slightly argue for having these be the same, with a preference for 
  # keeping it at the max delay (evaluates what the model could have predicted). 
  # Also, now that we have used the past seasons for parameter sweeping, I am
  # not sure we need different versions, so could argue for using 30 throughout. 
  eventual_days_provisional = 22L,
  eventual_days_final       = 30L,

  # ---- Fixed ----
  cache_file = "cyc_fit_cache.rds"
)
# A setting listed twice (e.g. both asof lines uncommented) would silently use the first.
if (anyDuplicated(names(CFG)))
  stop("CFG lists a setting twice: ", paste(unique(names(CFG)[duplicated(names(CFG))]),
       collapse = ", "), ". Comment out one of them.")

# ---------------------------------------------------------------------------
# FUNCTIONS
# ---------------------------------------------------------------------------

# ---- Input: aggregated counts (reference_date, report_date, count) ------------
# Every function sums `count`.

# Read aggregated counts from a CSV file.
read_cyc_counts <- function(path) {
  if (!file.exists(path)) stop("no counts file at ", path, " (CFG$data_file).")
  .check_counts(fread(path))
}

# Checks the counts and stops with a clear message if the file holds one row per case,
# bad counts, repeated date pairs, or negative delays.
.check_counts <- function(dt) {
  dt <- as.data.table(dt)
  need <- c("reference_date", "report_date", "count")
  miss <- setdiff(need, names(dt))
  if (length(miss))
    stop("input must be aggregated counts with columns ", paste(need, collapse = ", "),
         "; missing: ", paste(miss, collapse = ", "),
         ". If this is case-level data, aggregate it to one row per date pair first.")
  dt <- dt[, ..need]
  # Text dates must be YYYY-MM-DD. A date like 1/2/2023 (as Excel writes them) could be
  # January 2 or February 1, so other formats are refused.
  for (v in c("reference_date", "report_date")) {
    x <- dt[[v]]
    if (is.character(x) || is.factor(x)) {
      bad <- !is.na(x) & !grepl("^\\d{4}-\\d{2}-\\d{2}$", as.character(x))
      if (any(bad))
        stop("dates must be in YYYY-MM-DD format (e.g. 2023-01-02); `", v, "` has ",
             sum(bad), " value(s) like \"", as.character(x)[bad][1], "\". If the file ",
             "was opened and saved in Excel, use the original export instead.")
    }
  }
  # fread() stores dates as integers. Converting them to doubles makes counts from a
  # file and from the session identical.
  .dbl_date <- function(x) { x <- as.Date(as.character(x)); storage.mode(x) <- "double"; x }
  dt[, `:=`(reference_date = .dbl_date(reference_date), report_date = .dbl_date(report_date))]
  if (anyNA(dt)) {
    n_na <- vapply(dt, function(x) sum(is.na(x)), integer(1))
    stop("aggregated counts contain missing values: ",
         paste(sprintf("%s (%d)", names(n_na)[n_na > 0], n_na[n_na > 0]), collapse = ", "),
         "; first at row ", which(!complete.cases(dt))[1], ".")
  }
  if (any(dt$count < 0) || any(dt$count != round(dt$count)))
    stop("`count` must be non-negative whole numbers.")
  dt[, count := as.integer(count)]
  if (anyDuplicated(dt, by = c("reference_date", "report_date")))
    stop("aggregated counts must have one row per (reference_date, report_date).")
  if (any(dt$report_date < dt$reference_date))
    stop("aggregated counts contain report_date < reference_date (negative delay); ",
         "remove these before aggregating.")
  setorder(dt, reference_date, report_date)
  dt[]
}

# Runs baselinenowcast on one reporting triangle and returns draws for each reference
# date. The point estimate and prediction intervals both summarize these draws.
# max_delay is applied earlier, when the triangle is built.
.bnc_daily_draws <- function(rt, draws, scale_factor, prop_delay) {
  stopifnot(requireNamespace("baselinenowcast", quietly = TRUE))
  as.data.table(baselinenowcast::baselinenowcast(rt, draws = draws, scale_factor = scale_factor,
                                                 prop_delay = prop_delay))
}

# Horizons in days (0, 7, 14, ...) that get a nowcast. There is one for each weekly bin
# that may still be incomplete, ceiling(max_delay / 7) in all.
.DOW7 <- c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")
.cyc_horizons <- function(cfg) 7L * (seq_len(ceiling(cfg$max_delay / 7)) - 1L)

# Builds one daily reporting triangle for the whole record, with zeros on days with no
# cases. Each past-date nowcast trims it to its as-of date. The triangle runs to `end`
# or the latest report date, whichever is later. A nowcast passes its as-of date as `end`.
.cyc_full_triangle <- function(dt, cfg, end = NULL) {
  stopifnot(requireNamespace("baselinenowcast", quietly = TRUE))
  md <- as.integer(cfg$max_delay)
  w  <- dt[report_date >= reference_date]
  if (!nrow(w)) return(NULL)
  w  <- copy(w)[, delay := as.integer(report_date - reference_date)]
  agg <- w[delay <= md, .(count = sum(count)), by = .(reference_date, report_date)]
  if (!nrow(agg)) return(NULL)

  # Adds a zero row for each day with no cases. as_reporting_triangle() builds its rows
  # from the dates present, and a missing day would shorten the triangle. The rows run
  # to the as-of date (or the latest report date), not the latest diagnosis date. Days
  # at the end with no cases reported yet then keep a row, with NA for the delays not
  # yet observed. .cyc_snapshot() relies on the last row being the last day of
  # reporting when it blanks reports made after the as-of date.
  end  <- if (is.null(end)) max(dt$report_date) else max(as.Date(end), max(dt$report_date))
  span <- seq(min(dt$reference_date), end, by = "day")
  gap  <- setdiff(as.integer(span), as.integer(agg$reference_date))
  if (length(gap)) {
    gd  <- as.Date(gap, origin = "1970-01-01")
    agg <- rbind(agg, data.table(reference_date = gd, report_date = gd, count = 0L))
  }

  # truncate_to_delay() trims the triangle to max_delay. It stops with an error if the
  # data cover fewer delays than that.
  setorder(agg, reference_date, report_date)
  rt <- baselinenowcast::as_reporting_triangle(agg) |>
    baselinenowcast::truncate_to_delay(max_delay = md)
  rt
}

# Rebuilds the triangle as it looked on `asof`. Drops later reference dates and blanks
# reports made after `asof` (structure = 1 means daily reporting).
.cyc_snapshot <- function(rt_full, asof) {
  if (is.null(rt_full)) return(NULL)
  last <- max(as.Date(rownames(rt_full)))
  k <- as.integer(last - as.Date(asof))
  if (k <= 0L) return(rt_full)                  # as-of at or past the last row
  if (k >= nrow(rt_full)) return(NULL)          # before the record begins
  baselinenowcast::apply_reporting_structure(
    baselinenowcast::truncate_to_row(rt_full, k), 1)
}

# How many reference dates to pass to the model: the training volume it asks for plus
# 7 days per horizon. Fewer rows would change the answer, and more only add run time.
.hist_rows <- function(cfg)
  as.integer(ceiling(as.numeric(cfg$scale_factor) * as.integer(cfg$max_delay))) +
  7L * length(.cyc_horizons(cfg))

# Keeps the most recent `n_rows` reference dates of a triangle. The package has no
# function for this, so it subsets the matrix and copies the attributes back.
.trim_to_recent <- function(rt, n_rows) {
  if (is.null(rt) || nrow(rt) <= n_rows) return(rt)
  keep <- seq.int(nrow(rt) - n_rows + 1L, nrow(rt))
  out  <- unclass(rt)[keep, , drop = FALSE]
  a <- attributes(rt)                 # keep class and delays_unit
  a$dim <- dim(out); a$dimnames <- dimnames(out)
  attributes(out) <- a
  out
}

# Evaluates `expr` with the RNG set to `seed`, then restores the caller's RNG state.
# A NULL seed leaves the RNG alone.
.with_seed <- function(seed, expr) {
  if (is.null(seed)) return(expr)
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv())
          else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
            rm(".Random.seed", envir = globalenv()))
  set.seed(seed)
  expr
}

# Calls the model once as of `asof` and returns draws for each reference date in every
# bin. The evaluation and the sweep call this for many dates, so they build the
# whole-record triangle once and pass it in as `rt_full`. Otherwise it is built here.
.cyc_asof_draws <- function(dt, cfg, asof, draws_fn = .bnc_daily_draws,
                            rt_full = NULL) {
  if (is.null(rt_full)) rt_full <- .cyc_full_triangle(dt, cfg, end = asof)
  snap <- .cyc_snapshot(rt_full, asof)
  snap <- .trim_to_recent(snap, .hist_rows(cfg))
  if (is.null(snap) || !nrow(snap)) return(NULL)

  # The seed is cfg$seed plus the date, so rerunning a date gives the same draws. If the
  # model call fails this returns NULL, and .why_no_nowcast() finds out why.
  seed_i <- if (is.null(cfg$seed)) NULL else as.integer(cfg$seed) + as.integer(as.Date(asof))
  .with_seed(seed_i, tryCatch(
    draws_fn(snap, draws = cfg$draws,
             scale_factor = cfg$scale_factor, prop_delay = cfg$prop_delay),
    error = function(e) NULL))
}

# For each horizon h, totals the 7 days ending h days before `asof`. Returns the cases
# reported by `asof`, the nowcast, its prediction intervals, and the 23 quantiles used
# for WIS, all taken from the per-draw 7-day totals.
# Noting that this doesn't restrict as of to within the max delay window -- meaning 
# it is slightly different to what the model is seeing (which would only be counts within 
# the max delay, as part of the reporting triangle). This could lead to a plot
# where the "preliminary data" is not the minimum. 
.cyc_extract_horizons <- function(dd, dt, cfg, asof) {
  lv <- .pi_levels(cfg)
  q  <- c((1 - lv[1]) / 2, 1 - (1 - lv[1]) / 2,
          (1 - lv[2]) / 2, 1 - (1 - lv[2]) / 2)
  rows <- lapply(.cyc_horizons(cfg), function(h) {
    we <- asof - h
    wk <- dd[reference_date > we - 7L & reference_date <= we,
             .(total = sum(pred_count)), by = draw]
    if (!nrow(wk)) return(NULL)
    obs <- dt[reference_date > we - 7L & reference_date <= we &
              report_date <= asof, sum(count)]
    # The nowcast is the median of the per-draw totals.
    out <- data.table(week_ending = we, horizon = h,
                      observed = as.integer(obs),
                      nowcast  = round(median(wk$total), 1),
                      lo_in    = quantile(wk$total, q[1], names = FALSE),
                      hi_in    = quantile(wk$total, q[2], names = FALSE),
                      lo_out   = quantile(wk$total, q[3], names = FALSE),
                      hi_out   = quantile(wk$total, q[4], names = FALSE))
    # Keep 23 quantiles so WIS can be scored later, once the eventual total is known.
    out[, (.wis_col(.WIS_PROBS)) := as.list(quantile(wk$total, .WIS_PROBS,
                                                     names = FALSE))]
    out[]
  })
  rbindlist(rows)
}

# A 7-day window is in season if its Wednesday falls in cfg$season_months. If
# season_months is NULL, every window is in season.
.in_season <- function(week_ending, cfg) {
  sm <- if (is.null(cfg$season_months)) NULL else as.integer(cfg$season_months)
  if (is.null(sm)) return(rep(TRUE, length(week_ending)))
  m <- data.table::month(.win_wed(as.Date(week_ending)))
  m >= sm[1] & m <= sm[2]
}

# Marks each row as in season or not.
.add_season <- function(d, cfg) {
  d <- as.data.table(d)
  d[, in_season := .in_season(week_ending, cfg)]
  d[]
}

# ---- Prediction interval levels -----------------------------------------------
# Inside the code the bounds have generic names (lo_in, hi_in, lo_out, hi_out). Names
# for the levels (lo50, hi80, ...) appear only in exported tables.
.PI_DEFAULT <- c(0.50, 0.80)   # used only if cfg has no pi_levels (matches CFG)
.pi_levels <- function(cfg = NULL) {
  lv <- if (!is.null(cfg) && !is.null(cfg$pi_levels)) cfg$pi_levels else .PI_DEFAULT
  lv <- sort(as.numeric(lv))
  stopifnot(length(lv) == 2L, all(lv > 0 & lv < 1))
  lv
}
.pi_pct   <- function(levels) round(100 * levels)                    # e.g. 50 80
.pi_label <- function(levels) sprintf("%d/%d%% PI", .pi_pct(levels)[1], .pi_pct(levels)[2])
.pi_names <- function(levels) {                                      # export names
  p <- .pi_pct(levels)
  c(lo_in = sprintf("lo%d", p[1]), hi_in = sprintf("hi%d", p[1]),
    lo_out = sprintf("lo%d", p[2]), hi_out = sprintf("hi%d", p[2]))
}

# ---- Figure style ------------------------------------------------------------
# Every figure uses this theme (black axes, ticks, and text). Titles and captions are
# not drawn on the figures but go in the text pasted with each one. Each plotting
# function returns list(plot, title, caption, ...) with the run's dates, counts, and
# settings filled in, and print_caption() prints the title and caption.
.theme_cyc <- function(base_size = 11)
  ggplot2::theme_bw(base_size = base_size) +
  ggplot2::theme(axis.text    = ggplot2::element_text(colour = "black"),
                 axis.title   = ggplot2::element_text(colour = "black"),
                 axis.ticks   = ggplot2::element_line(colour = "black"),
                 panel.border = ggplot2::element_rect(colour = "black", fill = NA),
                 strip.background = ggplot2::element_rect(fill = "white", colour = "black"),
                 strip.text   = ggplot2::element_text(colour = "black"),
                 legend.text  = ggplot2::element_text(colour = "black"))

# Minor tick marks between axis labels (ggplot2 3.5 or later). Older versions get none.
.minor_ticks_guide <- function()
  if (utils::packageVersion("ggplot2") >= "3.5.0")
    ggplot2::guide_axis(minor.ticks = TRUE) else ggplot2::waiver()

# Formats dates for captions and messages, e.g. "July 3, 2023". It uses month.name
# because format("%B") follows the computer's language setting.
.us_date <- function(d) { d <- as.Date(d)
  paste0(month.name[as.integer(format(d, "%m"))], " ", as.integer(format(d, "%d")), ", ",
         format(d, "%Y")) }

# Print a figure's title and caption, to paste with it.
print_caption <- function(fig) {
  if (is.null(fig)) return(invisible(NULL))
  cat(strwrap(fig$title, 90), "", strwrap(fig$caption, 90), sep = "\n")
}

# WIS uses 11 central prediction intervals, which take 23 quantiles (both ends of each,
# plus the median).
.WIS_ALPHAS <- c(0.02, 0.05, 0.10, 0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90)
.WIS_PROBS  <- sort(unique(c(0.5, .WIS_ALPHAS / 2, 1 - .WIS_ALPHAS / 2)))
.wis_col    <- function(p) sprintf("q%03d", round(1000 * p))   # q010, q500, q990

# Returns cfg$asof, or yesterday if cfg$asof is NULL. A set date must be yesterday or
# earlier.
cyc_asof <- function(cfg, today = Sys.Date()) {
  if (is.null(cfg$asof)) return(as.Date(today) - 1L)
  a <- as.Date(cfg$asof)
  if (is.na(a) || a > as.Date(today) - 1L)
    stop("CFG$asof = ", format(cfg$asof), ": the as-of date must be yesterday or earlier ",
         "(today's reports are still arriving). Use NULL for the routine run.")
  a
}

# End dates of the display bins, counting back from `asof` in 7-day steps.
.cyc_bin_ends <- function(asof, n_bins) {
  as.Date(asof) - 7L * (0:(n_bins - 1L))
}

# Finds out why the model produced no draws as of `asof`. .cyc_asof_draws() returns
# only NULL on failure, and this repeats the call with a few draws to get the error.
.why_no_nowcast <- function(dt, cfg, asof, draws_fn = .bnc_daily_draws, rt_full = NULL) {
  if (is.null(rt_full)) rt_full <- .cyc_full_triangle(dt, cfg, end = asof)
  snap <- .trim_to_recent(.cyc_snapshot(rt_full, asof), .hist_rows(cfg))
  if (is.null(snap) || !nrow(snap)) return("the as-of date is before the start of the record")
  msg <- .with_seed(1L, tryCatch({
    suppressMessages(draws_fn(snap, draws = 10L, scale_factor = cfg$scale_factor,
                              prop_delay = cfg$prop_delay))
    NA_character_ }, error = function(e) conditionMessage(e)))
  if (is.na(msg)) return("the model call failed, then succeeded when repeated")
  msg <- gsub("\\s+", " ", gsub("\033\\[[0-9;]*[A-Za-z]", "", msg))
  if (grepl("only contain 0s", msg))
    return(paste("no case in the delay window was reported on its own diagnosis date,",
                 "which the method needs to estimate the delay"))
  msg
}

# Weekly bins as of `asof`, using only reports on or before that date. Bins that may be
# incomplete get a nowcast and prediction intervals from one model call. Older bins, if
# n_bins asks for them, show reported totals.
# This makes its own model call instead of reading the cached past nowcasts. The cache
# was built from later reports, and a past-date run must not use them.
cyc_weekly_bins <- function(dt, cfg, asof, n_bins = length(.cyc_horizons(cfg)),
                             draws_fn = .bnc_daily_draws) {
  asof     <- as.Date(asof)
  bin_ends <- .cyc_bin_ends(asof, n_bins)
  n_recent <- min(length(.cyc_horizons(cfg)), n_bins)     # bins that may be incomplete
  settled_ends <- if (n_recent < n_bins) bin_ends[(n_recent + 1L):n_bins]
                  else as.Date(character())

  # ---- recent bins: one model call as of asof, extract each horizon ---------
  dd <- .cyc_asof_draws(dt, cfg, asof, draws_fn)
  recent_dt <- data.table()
  why_none  <- NULL
  if (is.null(dd)) {
    why_none <- .why_no_nowcast(dt, cfg, asof, draws_fn)
    message("No nowcast could be produced as of ", .us_date(asof), ": ",
            why_none, ".")
  } else {
    pts <- .cyc_extract_horizons(dd, dt, cfg, asof)  # week_ending, horizon, observed, nowcast
    if (nrow(pts)) {
      pts <- .add_season(pts, cfg)               # mark in-season rows
      ap <- copy(pts)
      ap[, interval_ok := !is.na(lo_out)]
      # Publishing floor (cfg$min_obs_nowcast), applied only at the same-week horizon. If
      # the 7-day period ending on the as-of date has fewer cases reported so far, it
      # shows the reported count instead of a nowcast. This affects the display only. The
      # evaluation scores every period.
      mo <- if (is.null(cfg$min_obs_nowcast)) 0L else as.integer(cfg$min_obs_nowcast)
      ap[, nowcast_ok := observed >= mo | horizon != 0L]
      if (ap[!(nowcast_ok), .N])
        message(sprintf("%d of %d displayed period(s) withheld: fewer than %d cases reported so far.",
                        ap[!(nowcast_ok), .N], nrow(ap), mo))
      recent_dt <- ap[, .(week_ending, bin_start = week_ending - 6L, type = "nowcast",
                          horizon, observed, nowcast,
                          lo_in, hi_in, lo_out, hi_out, interval_ok, nowcast_ok)]
      # Withheld periods keep only their reported count.
      recent_dt[!(nowcast_ok), `:=`(nowcast = as.numeric(observed), interval_ok = FALSE,
                                    lo_in = NA_real_, hi_in = NA_real_,
                                    lo_out = NA_real_, hi_out = NA_real_)]
    }
  }

  # ---- older bins: observed totals ------------------------------------------
  settled_dt <- rbindlist(lapply(settled_ends, function(be) {
    obs <- dt[reference_date > be - 7L & reference_date <= be &
              report_date <= asof, sum(count)]
    data.table(week_ending = be, bin_start = be - 6L, type = "settled",
              horizon = NA_integer_,
              observed = as.integer(obs), nowcast = as.numeric(obs),
              lo_in = NA_real_, hi_in = NA_real_, lo_out = NA_real_, hi_out = NA_real_,
              interval_ok = NA, nowcast_ok = NA)
  }))

  # The empty template keeps the columns when there are no bins. That happens when the
  # nowcast fails and no older bins were asked for.
  empty <- data.table(week_ending = as.Date(character()), bin_start = as.Date(character()),
                      type = character(), horizon = integer(), observed = integer(),
                      nowcast = numeric(), lo_in = numeric(), hi_in = numeric(),
                      lo_out = numeric(), hi_out = numeric(), interval_ok = logical(),
                      nowcast_ok = logical())
  out <- rbind(empty, recent_dt, settled_dt, fill = TRUE)
  setorder(out, week_ending)
  # Callers check this before treating the newest bin as the current nowcast.
  setattr(out, "no_nowcast", why_none)
  out[]
}

# MMWR week and year. Weeks run Sunday to Saturday and belong to the year that contains
# their Wednesday.
.mmwr_year <- function(d) {
  d <- as.Date(d); wday <- as.integer(format(d, "%w"))   # 0=Sun..6=Sat
  as.integer(format(d + (3L - wday), "%Y"))              # year of this week's Wednesday
}
.mmwr_week <- function(d) {
  d <- as.Date(d); wday <- as.integer(format(d, "%w"))
  wed      <- d + (3L - wday)                             # Wednesday of this MMWR week
  yr       <- as.integer(format(wed, "%Y"))
  jan1     <- as.Date(sprintf("%d-01-01", yr))
  firstWed <- jan1 + ((3L - as.integer(format(jan1, "%w"))) %% 7L)  # first Wed of MMWR year
  as.integer(as.integer(wed - firstWed) %/% 7L) + 1L
}

# The Wednesday inside the 7-day window ending on `d` (each window has exactly one).
.win_wed <- function(d) {
  d <- as.Date(d); d - ((as.integer(format(d, "%w")) - 3L + 7L) %% 7L)
}

# Weekly reported counts on the same 7-day grid as the nowcast bins, counting back from
# `asof` and using only reports on or before it. epiweek lines up the years.
.cyc_seasonal_series <- function(dt, asof) {
  asof <- as.Date(asof)
  d <- as.data.table(dt)[!is.na(reference_date) &
                         report_date <= asof & reference_date <= asof]
  if (!nrow(d)) return(data.table())
  # bin each count to the grid end be = asof - 7k that satisfies reference in (be-7, be]
  d[, week_ending := asof - 7L * (as.integer(asof - reference_date) %/% 7L)]
  counts <- d[, .(observed = sum(count)), by = week_ending]
  # full grid of week-ends, back to the first window that is fully inside the data
  first_full <- min(d$reference_date) + 6L
  ends <- asof - 7L * (0:as.integer(ceiling(as.numeric(asof - min(d$reference_date)) / 7)))
  grid <- data.table(week_ending = ends[ends >= first_full])
  wk <- merge(grid, counts, by = "week_ending", all.x = TRUE)
  wk[is.na(observed), observed := 0L]
  wk[, epiyear := .mmwr_year(.win_wed(week_ending))]  # the year of the window's Wednesday
  wk[, epiweek := .mmwr_week(.win_wed(week_ending))]  # MMWR week 1-53 (its Wednesday)
  setorder(wk, week_ending)
  wk[]
}

# Seasonal plot. The current season is on real dates, with prior years overlaid by MMWR
# week and the nowcast weeks dashed inside their prediction interval bands. Draws to the
# active device and returns list(plot, title, caption, data).
plot_cyc_seasonal <- function(dt, cfg, bins, asof) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    message("ggplot2 not available; skipping plot."); return(invisible(NULL))
  }
  library(ggplot2)
  asof <- as.Date(asof)
  wk <- .cyc_seasonal_series(dt, asof)
  if (!nrow(wk)) { message("No data for seasonal plot."); return(invisible(NULL)) }
  # The current season is the year of the Wednesday in the as-of date's 7-day period.
  cur_year    <- .mmwr_year(.win_wed(asof))
  prior_years <- sort(setdiff(unique(wk$epiyear), cur_year))
  W0          <- .mmwr_week(.win_wed(asof))         # MMWR week of the as-of date's 7-day period

  # The x-axis is real dates. Prior-year weeks are placed on this season by MMWR week.
  map_x <- function(epiweek, epiyear, week_ending)
    data.table::fifelse(epiyear == cur_year, week_ending, asof + 7L * (epiweek - W0))
  wk[, plot_x := map_x(epiweek, epiyear, week_ending)]

  nc <- as.data.table(bins)[type == "nowcast"]
  if (!nrow(nc))
    stop("no nowcast was produced as of ", .us_date(asof),
         if (!is.null(attr(bins, "no_nowcast"))) paste0(": ", attr(bins, "no_nowcast")), ".")
  nc[, epiweek := .mmwr_week(.win_wed(week_ending))]
  nc[, plot_x  := week_ending]                      # current season -> true dates
  nc_weeks <- nc$week_ending
  # Identical draws give a zero-width prediction interval, which is correct when no more
  # cases are expected. Periods withheld by the publishing floor are dropped from the
  # nowcast series, and their hollow marker still shows the count reported so far.
  if ("nowcast_ok" %in% names(nc)) {
    n_guard <- nc[nowcast_ok %in% FALSE, .N]
    if (n_guard) message(sprintf(
      "%d period(s) withheld from the nowcast series (too few reported cases).", n_guard))
    nc <- nc[!(nowcast_ok %in% FALSE)]
    if (!nrow(nc)) stop("every displayed period was withheld by the publishing floor; ",
                        "lower cfg$min_obs_nowcast or check the input data.")
  }

  wk[, is_nc := week_ending %in% nc_weeks]
  cur_obs <- wk[epiyear == cur_year & !is_nc]      # current season, fully reported
  cur_par <- wk[epiyear == cur_year &  is_nc]      # current season, reported-so-far (partial)

  # Current-season line: solid through reported weeks, dashed across nowcast weeks.
  ncs <- nc[order(week_ending)]
  solid_line <- rbind(cur_obs[, .(plot_x, y = as.numeric(observed))],
                      ncs[1, .(plot_x, y = nowcast)])
  dash_line  <- ncs[, .(plot_x, y = nowcast)]

  # One color for the current season (reported, then nowcast), and muted colors for the
  # prior years.
  BLUE   <- "#1f6cb0"
  rep_lab    <- sprintf("%d reported", cur_year)
  # The point estimate is the median of the draws, at the center of its prediction
  # intervals.
  nc_lab     <- sprintf("%d nowcast (point estimate, %s)", cur_year, .pi_label(.pi_levels(cfg)))
  hollow_lab <- sprintf("%d reported so far, incomplete", cur_year)
  np <- length(prior_years)
  muted_pal <- c("#9c964a", "#b08968", "#8e7c9c", "#6f9e8f", "#c2a35a", "#7d9aa8")
  prior_cols <- setNames(muted_pal[((seq_len(np) - 1L) %% length(muted_pal)) + 1L],
                         rev(as.character(prior_years)))   # newest first
  # One legend: current-season items first, then prior years newest-first.
  col_vals <- c(setNames(BLUE, rep_lab), setNames(BLUE, nc_lab),
                setNames(BLUE, hollow_lab), prior_cols)
  col_brks <- c(rep_lab, nc_lab, hollow_lab, rev(as.character(prior_years)))
  ov_shape <- c(NA, NA, 21, rep(NA, np))
  ov_lty   <- c(1,  2,  0, rep(1, np))                     # dashes/dots per key
  ov_fill  <- c(NA, NA, "white", rep(NA, np))

  # x breaks counted from asof, labeled every 4 weeks with weekly minor ticks.
  xr  <- range(wk$plot_x)
  maj <- sort(unique(c(rev(seq(asof, xr[1], by = -28L)), seq(asof, xr[2], by = 28L))))
  mnr <- sort(unique(c(rev(seq(asof, xr[1], by = -7L)),  seq(asof, xr[2], by = 7L))))

  # Put the legend in the top corner with more headroom.
  span <- as.numeric(xr[2] - xr[1])
  lmax <- max(c(wk[plot_x <= xr[1] + 0.42 * span, observed], 0))
  rmax <- max(c(wk[plot_x >= xr[2] - 0.42 * span, observed], 0))
  put_left <- lmax <= rmax
  leg_pos  <- if (put_left) c(0.01, 0.985) else c(0.99, 0.985)
  leg_jus  <- if (put_left) c(0, 1)        else c(1, 1)

  p <- ggplot() +
    # prior epi years: thin muted colours, aligned by MMWR week
    geom_line(data = wk[epiyear != cur_year],
              aes(plot_x, observed, group = epiyear, colour = factor(epiyear)),
              linewidth = 0.6) +
    # marker at the as-of date (the end of the most recent 7-day period)
    geom_vline(xintercept = asof, linetype = "dashed", colour = "grey55", linewidth = 0.4) +
    # nowcast prediction intervals as outer and inner bands, in the line's blue
    geom_ribbon(data = nc, aes(plot_x, ymin = lo_out, ymax = hi_out),
                fill = BLUE, alpha = 0.16) +
    geom_ribbon(data = nc, aes(plot_x, ymin = lo_in,  ymax = hi_in),
                fill = BLUE, alpha = 0.34) +
    # current season: solid through reported weeks, dashed across nowcast weeks
    geom_line(data = solid_line, aes(plot_x, y, colour = rep_lab), linewidth = 1.2) +
    geom_line(data = dash_line,  aes(plot_x, y, colour = nc_lab), linewidth = 1.2, linetype = "22") +
    # raw counts already reported for those still-incomplete weeks (hollow)
    geom_point(data = cur_par, aes(plot_x, observed, colour = hollow_lab),
               shape = 21, fill = "white", stroke = 0.9, size = 2) +
    scale_colour_manual(values = col_vals, breaks = col_brks, name = NULL,
                        guide = guide_legend(override.aes = list(
                          shape = ov_shape, linetype = ov_lty, fill = ov_fill))) +
    scale_x_date(breaks = maj, minor_breaks = mnr,
                 labels = paste(month.abb[as.integer(format(maj, "%m"))], format(maj, "%d")),
                 guide = .minor_ticks_guide(), expand = expansion(mult = c(0.01, 0.01))) +
    # dense y ticks for reading off counts, with 0 on the x-axis
    scale_y_continuous(n.breaks = 12, minor_breaks = waiver(),
                       expand = expansion(mult = c(0, 0.05))) +
    labs(x = sprintf("Week-ending date, %d", cur_year),
         y = "Cases") +
    .theme_cyc(base_size = 13) +
    theme(legend.justification = leg_jus,
          legend.background = element_rect(fill = grDevices::adjustcolor("white", 0.6), colour = NA),
          legend.key = element_rect(fill = NA, colour = NA),
          legend.key.width = unit(1.1, "cm"),   # long enough to show the dash pattern
          legend.text = element_text(size = 11),
          axis.text.x = element_text(angle = 45, hjust = 1),
          panel.grid = element_blank()) +
    (if (utils::packageVersion("ggplot2") >= "3.5.0")
       theme(legend.position = "inside", legend.position.inside = leg_pos)
     else theme(legend.position = leg_pos))
  print(p)
  pp <- .pi_pct(.pi_levels(cfg))
  title <- paste0("Observed and nowcasted cyclosporiasis cases among New York City residents ",
                  "by diagnosis week, using reports received through ", .us_date(asof))
  caption <- sprintf(paste0("Each point is a 7-day total of cases by diagnosis date. For the recent, ",
                            "still-incomplete weeks, the dashed line is the nowcast (median) with its ",
                            "%d%% and %d%% prediction intervals (dark and light bands), and hollow ",
                            "points are the cases reported so far. Earlier seasons are overlaid by ",
                            "MMWR week for comparison."), pp[1], pp[2])
  # The current 7-day period's numbers, so the caption carries them.
  cur <- as.data.table(bins)[type == "nowcast" & week_ending == asof]
  if (nrow(cur)) {
    caption <- paste(caption, sprintf(
      "For diagnoses in the week ending %s, %d cases had a laboratory report received by then.",
      .us_date(asof), as.integer(cur$observed)))
    caption <- paste(caption,
      if (isFALSE(cur$nowcast_ok))
        sprintf("No nowcast is shown for this week because fewer than %d cases have been reported.",
                as.integer(cfg$min_obs_nowcast))
      else sprintf(paste0("Once all reports are in, we nowcast that about %d cases will eventually ",
                          "be reported. The %d%% prediction interval (PI) is %d–%d cases (dark blue ",
                          "band), and the %d%% PI is %d–%d cases (light blue band)."),
                   round(cur$nowcast), pp[1], round(cur$lo_in), round(cur$hi_in),
                   pp[2], round(cur$lo_out), round(cur$hi_out)))
    # Once the data reach eventual_days_final past the as-of date, compare with the
    # eventual total. It was not known when the nowcast was made, and the sentence says so.
    days  <- as.integer(cfg$eventual_days_final)
    known <- asof + days
    if (max(as.data.table(dt)$report_date) >= known) {
      ev <- .cyc_eventual(as.data.table(dt), cfg, days)[week_ending == asof, eventual]
      if (length(ev) == 1L && !is.na(ev)) {
        inside <- if (isFALSE(cur$nowcast_ok) || is.na(cur$lo_out)) "" else
          if (ev >= cur$lo_in && ev <= cur$hi_in) sprintf(", within the %d%% PI", pp[1]) else
          if (ev >= cur$lo_out && ev <= cur$hi_out)
            sprintf(", within the %d%% PI but outside the %d%% PI", pp[2], pp[1]) else
          sprintf(", outside the %d%% PI", pp[2])
        caption <- paste(caption, sprintf(paste0(
          "Looking back, the week's eventual total (cases reported within %d days of diagnosis, ",
          "known by %s) was %d%s."), days, .us_date(known), as.integer(ev), inside))
      }
    }
  }

  # Table of what is plotted, one row per point. `role` is the series, plot_x the
  # display date, and week_ending the true date.
  NAr <- NA_real_
  tidy <- function(d, role, val)
    if (nrow(d)) d[, .(as_of = asof, role = role, epiyear, epiweek,
                       week_ending, plot_x, cases = as.numeric(get(val)),
                       lo_in = NAr, hi_in = NAr, lo_out = NAr, hi_out = NAr)] else NULL
  plot_data <- rbindlist(list(
    tidy(wk[epiyear != cur_year], "prior_year", "observed"),
    tidy(cur_obs, "reported", "observed"),
    tidy(cur_par, "reported_so_far_incomplete", "observed"),
    if (nrow(nc)) nc[, .(as_of = asof, role = "nowcast", epiyear = cur_year, epiweek,
                         week_ending, plot_x, cases = as.numeric(nowcast),
                         lo_in, hi_in, lo_out, hi_out)]
  ), use.names = TRUE)
  setorder(plot_data, week_ending, role)
  # Name the bound columns for the configured levels (e.g. lo50, hi80).
  pin <- .pi_names(.pi_levels(cfg))
  setnames(plot_data, names(pin), unname(pin))

  invisible(list(plot = p, title = title, caption = caption, data = plot_data[]))
}

# ---- Shared with the evaluation and the parameter sweep ------------------------

# 7-day eventual totals, counting reports made up to `days` after diagnosis, for weeks
# at least that old. Every week is measured at the same age. Reports after max_delay
# are included, and the score reflects what the model's window misses.
.cyc_eventual <- function(dt, cfg, days = cfg$eventual_days_final) {
  latest <- max(dt$report_date)
  grid <- data.table(reference_date =
            seq(min(dt$reference_date), max(dt$reference_date), by = "day"))
  daily <- dt[as.integer(report_date - reference_date) <= days,
              .(n = sum(count)), by = reference_date][grid, on = "reference_date"]
  daily[is.na(n), n := 0L]
  setorder(daily, reference_date)
  daily[, eventual := frollsum(n, 7L, align = "right")]
  daily[!is.na(eventual) & reference_date + days <= latest,
        .(week_ending = reference_date, eventual)]
}

# Fingerprint of the named functions' code, without comments. It shows when saved
# results were built by different code.
.history_fingerprint <- function(fns = .HISTORY_FNS, env = environment()) {
  src <- vapply(fns, function(f) {
    if (!exists(f, envir = env)) return(paste0("<missing:", f, ">"))
    paste(deparse(get(f, envir = env)), collapse = "\n")
  }, character(1))
  tf <- tempfile(); on.exit(unlink(tf), add = TRUE)
  writeLines(paste(fns, src, sep = "::", collapse = "\n\n"), tf)
  unname(tools::md5sum(tf))
}

# ===========================================================================
# FLIPBOOK. For each of the six most recent 7-day periods whose eventual totals are
# known by the as-of date, the nowcast made on the period's last day, compared with
# that total. Writes a GIF (needs gifski) or a static grid only when asked.
# ===========================================================================

# Eventual totals as known on `asof`. For each 7-day period ending on `ends`, counts
# the cases reported within `days` of diagnosis and on or before `asof`.
.cyc_eventual_as_of <- function(dt, ends, asof, days) {
  asof <- as.Date(asof)
  rbindlist(lapply(as.Date(ends), function(be) data.table(
    week_ending = be,
    eventual = dt[reference_date > be - 7L & reference_date <= be & report_date <= asof &
                  as.integer(report_date - reference_date) <= days, sum(count)])))
}

.FB_BLUE <- "#1f6cb0"; .FB_EVECOL <- "black"
.FB_EVE  <- "eventual total"
.FB_REP  <- "reported so far"
.FB_NC   <- .fb_nc_lab_default <- "nowcast (point estimate, prediction interval)"
# Pass .fb_nc_lab(cfg) to name the configured levels in the legend.
.fb_nc_lab <- function(cfg) sprintf("nowcast (point estimate, %s)", .pi_label(.pi_levels(cfg)))

# Flipbook legend: eventual (solid), reported (solid), nowcast (dashed).
.fb_colour_scale <- function(nc_lab = .FB_NC)
  ggplot2::scale_colour_manual(
    values = c(setNames(.FB_EVECOL, .FB_EVE), setNames(.FB_BLUE, .FB_REP), setNames(.FB_BLUE, nc_lab)),
    breaks = c(.FB_EVE, .FB_REP, nc_lab), name = NULL,
    guide = ggplot2::guide_legend(override.aes = list(linetype = c(1, 1, 2))))

# One flipbook frame. `b` holds the bins as of `asof`, already clipped to the window.
.cyc_flipbook_frame_plot <- function(asof, b, eventual, xlim, ylim, nc_lab = .FB_NC) {
  library(ggplot2)
  asof <- as.Date(asof); b <- as.data.table(b); nc <- b[type == "nowcast"]
  wt <- seq(xlim[2], xlim[1], by = -7L)                    # every week-ending in the window
  p <- ggplot() +
    geom_line(data = eventual, aes(week_ending, eventual, colour = .FB_EVE), linewidth = 0.9) +
    geom_point(data = eventual, aes(week_ending, eventual), colour = .FB_EVECOL, size = 1, show.legend = FALSE)
  if (nrow(nc)) p <- p +
    geom_ribbon(data = nc, aes(week_ending, ymin = lo_out, ymax = hi_out), fill = .FB_BLUE, alpha = 0.15) +
    geom_ribbon(data = nc, aes(week_ending, ymin = lo_in,  ymax = hi_in),  fill = .FB_BLUE, alpha = 0.30)
  p <- p + geom_line(data = b, aes(week_ending, observed, colour = .FB_REP), linewidth = 1.1)
  if (nrow(nc)) p <- p +
    geom_line(data = nc, aes(week_ending, nowcast, colour = nc_lab), linewidth = 1.1, linetype = "22")
  p +
    geom_vline(xintercept = asof, linetype = "dashed", colour = "grey55", linewidth = 0.4) +
    # Each frame names its as-of date, since a GIF frame has no caption beside it.
    annotate("text", x = asof, y = Inf, label = sprintf("as of %s", format(asof, "%m/%d/%y")),
             hjust = 1.05, vjust = 1.5, size = 4) +
    .fb_colour_scale(nc_lab) +
    scale_x_date(breaks = wt, labels = function(x) format(x, "%m/%d"), limits = xlim) +
    scale_y_continuous(limits = ylim, n.breaks = 10, expand = expansion(mult = c(0, 0.05))) +
    labs(x = "Week-ending of diagnosis", y = "Cases") +
    .theme_cyc(base_size = 15) +
    theme(panel.grid = element_blank(), legend.position = "bottom",
          legend.key.width = unit(1.1, "cm"),
          axis.text.x = element_text(angle = 45, hjust = 1, size = 10))
}

# Static small-multiples grid (one panel per as-of date) for the .docx.
.cyc_flipbook_grid_plot <- function(allf, tr, xlim, ylim, nc_lab = .FB_NC) {
  library(ggplot2)
  lv <- format(sort(unique(allf$asof)), "%m/%d/%y")
  allf[, asof_lab := factor(format(asof, "%m/%d/%y"), levels = lv)]
  tr[,   asof_lab := factor(format(asof, "%m/%d/%y"), levels = lv)]
  nc <- allf[type == "nowcast"]
  wt  <- seq(xlim[2], xlim[1], by = -7L)                   # weekly grid
  maj <- rev(wt[seq(1L, length(wt), by = 3L)])             # label every 3rd week
  ggplot() +
    geom_line(data = tr, aes(week_ending, eventual, colour = .FB_EVE), linewidth = 0.7) +
    geom_ribbon(data = nc, aes(week_ending, ymin = lo_out, ymax = hi_out), fill = .FB_BLUE, alpha = 0.15) +
    geom_ribbon(data = nc, aes(week_ending, ymin = lo_in,  ymax = hi_in),  fill = .FB_BLUE, alpha = 0.30) +
    geom_line(data = allf, aes(week_ending, observed, colour = .FB_REP), linewidth = 0.8) +
    geom_line(data = nc, aes(week_ending, nowcast, colour = nc_lab), linewidth = 0.8, linetype = "22") +
    geom_vline(data = unique(allf[, .(asof, asof_lab)]), aes(xintercept = asof),
               linetype = "dashed", colour = "grey60", linewidth = 0.3) +
    facet_wrap(~ asof_lab) +
    .fb_colour_scale(nc_lab) +
    scale_x_date(breaks = maj, minor_breaks = wt, labels = function(x) format(x, "%m/%d"),
                 limits = xlim, guide = .minor_ticks_guide()) +
    scale_y_continuous(limits = ylim, n.breaks = 8, expand = expansion(mult = c(0, 0.05))) +
    labs(x = NULL, y = "Cases") +
    .theme_cyc(base_size = 12) +
    theme(panel.grid = element_blank(), legend.position = "bottom",
          legend.key.width = unit(1.1, "cm"),
          axis.text.x = element_text(angle = 45, hjust = 1, size = 8))
}

# Builds the flipbook over `n_frames` consecutive 7-day periods. The most recent ends
# cfg$eventual_days_provisional days before the as-of date, which makes every period's
# eventual total known by then. Uses only reports received by the as-of date.
# Returns the static grid (`plot`), its title and caption, the frame plots, and the
# data. Writes files only when asked.
make_cyc_flipbook <- function(dt, cfg, n_frames = 6L, n_weeks_show = 18L,
                              run_date = cyc_asof(cfg) + 1L, draws_fn = .bnc_daily_draws,
                              gif_file = NULL, grid_file = NULL,
                              save_gif = FALSE, save_grid = FALSE, fps = 1.4) {
  asof_now   <- as.Date(run_date) - 1L
  # save_gif or save_grid = TRUE writes files with default names, unless a path is
  # given. A current run's files carry the run date, and a past-date run's carry
  # "retro_" and its as-of date.
  stamp <- if (asof_now < Sys.Date() - 1L) paste0("retro_", format(asof_now, "%Y%m%d"))
           else format(as.Date(run_date), "%Y%m%d")
  if (isTRUE(save_gif)  && is.null(gif_file))  gif_file  <- sprintf("cyc_flipbook_%s.gif", stamp)
  if (isTRUE(save_grid) && is.null(grid_file)) grid_file <- sprintf("cyc_flipbook_grid_%s.png", stamp)
  days       <- as.integer(cfg$eventual_days_provisional)
  dt         <- as.data.table(dt)[report_date <= asof_now]   # nothing after the as-of date
  asof_dates <- sort(asof_now - days - 7L * (0:(n_frames - 1L)))   # period ends, oldest first
  if (!nrow(dt) || max(asof_dates) > max(dt$reference_date)) {
    message("No flipbook as of ", .us_date(asof_now), ": its newest period would end ",
            .us_date(max(asof_dates)), ", after the latest diagnosis in the data",
            if (nrow(dt)) paste0(" (", .us_date(max(dt$reference_date)), ")"), ".")
    return(invisible(NULL))
  }
  win_end    <- max(asof_dates)
  xlim  <- c(win_end - (n_weeks_show - 1L) * 7L, win_end)
  eventual <- .cyc_eventual_as_of(dt, seq(xlim[1], xlim[2], by = 7L), asof_now, days)

  frames <- lapply(asof_dates, function(a)
    as.data.table(cyc_weekly_bins(dt, cfg, asof = a, n_bins = n_weeks_show,
                                   draws_fn = draws_fn))[week_ending >= xlim[1] & week_ending <= xlim[2]])
  ymax <- max(eventual$eventual, unlist(lapply(frames, function(b) b[type == "nowcast", hi_out])), na.rm = TRUE)
  ylim <- c(0, ymax * 1.05)
  nc_lab <- .fb_nc_lab(cfg)                        # legend label carries the prediction interval levels

  plots <- Map(function(a, b) .cyc_flipbook_frame_plot(a, b, eventual, xlim, ylim, nc_lab),
               asof_dates, frames)

  allf <- rbindlist(Map(function(a, b) { b <- copy(b); b[, asof := a]; b }, asof_dates, frames))
  tr   <- rbindlist(lapply(asof_dates, function(a) { t <- copy(eventual); t[, asof := a]; t }))
  grid <- .cyc_flipbook_grid_plot(allf, tr, xlim, ylim, nc_lab)

  if (!is.null(gif_file)) {
    if (requireNamespace("gifski", quietly = TRUE)) {
      tmp <- file.path(tempdir(), sprintf("cycfb_%02d.png", seq_along(plots)))
      for (i in seq_along(plots))
        ggplot2::ggsave(tmp[i], plots[[i]], width = 8, height = 4.5, dpi = 110)
      gifski::gifski(tmp, gif_file, width = 880, height = 495, delay = 1 / fps, progress = FALSE)
      message("Wrote flipbook GIF: ", gif_file)
    } else message("`gifski` not installed; skipping GIF (install.packages('gifski')).")
  }
  if (!is.null(grid_file)) {
    ggplot2::ggsave(grid_file, grid, width = 11, height = 6.5, dpi = 130)
    message("Wrote flipbook grid: ", grid_file)
  }
  title <- sprintf("Nowcast performance for recent periods with at least %d days elapsed", days)
  n_word <- if (n_frames <= 10) c("one", "two", "three", "four", "five", "six", "seven",
                                  "eight", "nine", "ten")[n_frames] else as.character(n_frames)
  caption <- sprintf(paste0("Each panel shows one of %s consecutive 7-day periods, the most recent ",
                            "ending %s, %d days before the %s as-of date, so that each period's ",
                            "eventual total was known by then. Each panel compares the nowcast as of ",
                            "the period's last day with the counts reported by then and the period's ",
                            "eventual total."),
                     n_word, .us_date(max(asof_dates)), days, .us_date(asof_now))
  # `plot` is the static grid of all frames. `plots` holds the frames, for paging or the
  # GIF.
  invisible(list(plot = grid, title = title, caption = caption, plots = plots, asof_dates = asof_dates,
                 eventual = eventual, xlim = xlim, ylim = ylim))
}

# ===========================================================================
# RUN  -- run everything above once, then the steps in order: the data, the nowcast,
# the seasonal figure, and the flipbook. The routine run does this daily in season.
# ===========================================================================

## ---- Step 1: data -----------------------------------------------------------
# Reads the aggregated counts from CFG$data_file, or takes `dt_cyc` from the session if
# data_file is NULL. The message says which data the run uses.
if (is.null(CFG$data_file)) {
  if (!exists("dt_cyc")) stop("CFG$data_file is NULL but no `dt_cyc` is in the session.")
  dt_cyc <- .check_counts(dt_cyc)
} else {
  dt_cyc <- read_cyc_counts(CFG$data_file)
}
stopifnot(nrow(dt_cyc) > 0)
message("Counts (", if (is.null(CFG$data_file)) "dt_cyc in the session" else CFG$data_file, "): ",
        format(sum(dt_cyc$count), big.mark = ","), " cases, diagnosed ",
        .us_date(min(dt_cyc$reference_date)), " to ", .us_date(max(dt_cyc$reference_date)),
        "; reports through ", .us_date(max(dt_cyc$report_date)), ".")

## ---- Step 2: the nowcast, as non-overlapping weekly bins -------------------
# As of CFG$asof, or yesterday if it is NULL (today's reports are still arriving). A
# past date rebuilds that day's nowcast.
asof_now <- cyc_asof(CFG)
if (!is.null(CFG$asof))
  message("Past-date run", if (is.null(CFG$data_file)) " on counts from the session",
          ": nowcasting as of ", .us_date(asof_now), ", using only reports received by ",
          "then. Set CFG$asof <- NULL for the routine run.")
bins <- cyc_weekly_bins(dt_cyc, CFG, asof = asof_now)  # the weeks that may be incomplete

if (!is.null(attr(bins, "no_nowcast"))) {
  cyc_out <- data.table()                 # the reason was printed above
} else if (!nrow(bins)) {
  message("Nothing to nowcast as of ", .us_date(asof_now), ": the latest diagnosis in the data is ",
          .us_date(max(dt_cyc$reference_date)), ". To nowcast a past date, set CFG$asof ",
          "(e.g. as.Date(\"2026-07-14\")).")
  cyc_out <- data.table()
} else {
  # The current nowcast is the most recent bin. Prediction interval columns are named
  # for the levels.
  cyc_out <- bins[week_ending == max(week_ending),
                  .(week_ending, bin_start, observed,
                    nowcast, lo_in, hi_in, lo_out, hi_out)]
  setnames(cyc_out, names(.pi_names(.pi_levels(CFG))), unname(.pi_names(.pi_levels(CFG))))
  print(cyc_out)

  ## ---- Step 3: seasonal figure ------------------------------------------------
  # Reported weekly counts compared with prior years, plus the nowcast and its
  # prediction intervals for the recent, still-incomplete weeks. Returns the plot, its
  # title and caption, and a table of what is plotted.
  fig <- plot_cyc_seasonal(dt_cyc, CFG, bins, asof = asof_now)
  print_caption(fig)             # title and caption to paste with the figure
  cyc_plot_data <- fig$data
  print(cyc_plot_data)            # or:  View(cyc_plot_data)
  # ggplot2::ggsave("cyc_seasonal_nowcast.png", fig$plot, width = 11, height = 5.5, dpi = 120)
}

## ---- Step 4: performance flipbook ---------------------------------------------
# The nowcast for each of the six most recent periods whose eventual totals are known
# by the as-of date (one model call per frame).
fb <- make_cyc_flipbook(dt_cyc, CFG)
fb$plot                                # static small-multiples (all frames)
print_caption(fb)
# for (p in fb$plots) print(p)         # page through the frames
# To save files with default names and dates (a past-date run writes
# cyc_flipbook_retro_<asof>.gif, and the GIF needs gifski):
# make_cyc_flipbook(dt_cyc, CFG, save_gif = TRUE, save_grid = TRUE)
