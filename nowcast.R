# =============================================================================
# Nowcast of recent 7-day case totals for a seasonal disease (cyclosporiasis in NYC by
# default), which can be run daily. From counts by reference date and report date,
# baselinenowcast simulates each recent day's eventual count many times. Within one
# simulation the seven days share the same estimated delay. Their values are added to
# give one simulated 7-day total, and the prediction interval is taken from these totals.
# The recent 7-day totals and their prediction intervals are shown against prior
# seasons.
#
# The settings here also serve evaluation.R, parameter_sweep.R, and
# descriptive_figures.R.
# =============================================================================

# Packages for all four scripts.
if (!requireNamespace("ggplot2", quietly = TRUE) || utils::packageVersion("ggplot2") < "4.0.0")
  stop("These scripts need ggplot2 4.0 or later; run install.packages(\"ggplot2\").")
suppressWarnings(suppressMessages({ library(data.table); library(ggplot2); library(baselinenowcast) }))

# ---------------------------------------------------------------------------
# CONFIG
# ---------------------------------------------------------------------------
CFG <- list(
  # ---- Each run ----
  # data_file: a CSV of counts by reference_date and report_date, or NULL to use
  # `dt_cyc`, a table with the same three columns already in the R session. asof: the
  # last day of reports used, or NULL for yesterday. A past date rebuilds that day's
  # nowcast from the records as they read now.
  # To reproduce the manuscript (as of July 14, 2026):
  data_file = "cyc_counts_nyc.csv",
  asof      = as.Date("2026-07-14"),
  # Routine run, each day in season:
  # data_file = NULL,
  # asof      = NULL,

  # ---- The data ----
  record_start = as.Date("2023-01-01"),   # first reference date the counts cover
  disease      = "cyclosporiasis",        # for figure titles: "<disease> cases among
  jurisdiction = "New York City",         #   <jurisdiction> residents"

  # ---- Seasons ----
  # First and last calendar months, inclusive. A first month after the last crosses the
  # new year (c(10L, 3L) is October to March), and seasons are then named by the year they
  # start. Only in-season weeks are evaluated. Choose from f1 (descriptive_figures.R).
  season_months = c(5L, 8L),
  train_years   = 2023:2025,   # seasons used to choose the settings
  holdout_year  = 2026L,       # season held out to test them

  # ---- Publishing ----
  # The same-week nowcast is withheld until this many cases are reported (0 shows all).
  # Choose from reported_band_table(val_tr) (evaluation.R, Step 2).
  min_obs_nowcast = 5L,
  pi_levels       = c(0.50, 0.80),   # prediction interval levels, c(inner, outer)

  # ---- Method (changing these or pi_levels rebuilds the evaluation's cache) ----
  # max_delay: days of reporting delay modeled. Choose the delay by which 99% of cases are
  # reported (f3$thresholds, descriptive_figures.R).
  max_delay    = 22L,
  # scale_factor sets the training volume (a multiple of max_delay), and prop_delay the
  # share of it used to estimate the delay. Choose both with parameter_sweep.R.
  scale_factor = 5L,
  prop_delay   = 0.7,
  draws        = 1000L,   # simulated values per nowcast
  seed         = 1L,      # draws for an as-of date use seed + date (NULL = unseeded)

  # ---- Evaluation ----
  # Days of reports counted in the eventual total that scores nowcasts after the season.
  # It can be the same as or longer than max_delay. A longer delay includes in the scores
  # the late reports the model leaves out, which are most common when a season reports
  # more slowly than the training seasons. A 7-day period is scored once the data reach
  # this many days past its last day. Choose the delay at which the completeness curve
  # levels off (f3$data, descriptive_figures.R). Changing it rebuilds the evaluation's
  # cache.
  eventual_days_final = 30L,

  # ---- Figures ----
  # Saved PNGs are drawn at their printed size, at most fig_max_width inches wide, and
  # sized to fig_max_px pixels on the longer side (the journal's limit) or, without a
  # limit, saved at fig_dpi. fig_font_size is the base font in points.
  fig_max_width = 6.5,
  fig_max_px    = 1200L,
  fig_dpi       = 300L,
  fig_font_size = 13
)
# A setting listed twice (e.g. both asof lines uncommented) would use only the first.
if (anyDuplicated(names(CFG)))
  stop("CFG lists a setting twice: ", paste(unique(names(CFG)[duplicated(names(CFG))]),
       collapse = ", "), ". Comment out one of them.")

# ---------------------------------------------------------------------------
# FUNCTIONS
# ---------------------------------------------------------------------------

# ---- Input of aggregated counts (reference_date, report_date, count) ----------
# Every function sums `count`.

read_cyc_counts <- function(path) {
  if (!file.exists(path)) stop("no counts file at ", path, " (CFG$data_file).")
  .check_counts(fread(path))
}

# Checks the counts and stops with a message if the file holds one row per case,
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
  # Text dates must be YYYY-MM-DD. Other formats can be ambiguous. A date like 1/2/2023,
  # as Excel writes it, could be January 2 or February 1.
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
  as.data.table(baselinenowcast(rt, draws = draws, scale_factor = scale_factor,
                                                 prop_delay = prop_delay))
}

# Horizons in days (0, 7, 14, ...) that get a nowcast. There is one for each weekly bin
# that may still be incomplete, ceiling(max_delay / 7) in all.
.DOW7 <- c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")
.cyc_horizons <- function(cfg) 7L * (seq_len(ceiling(cfg$max_delay / 7)) - 1L)

# Horizon names shared by tables, captions, and figure axes.
# .horizon_label() gives "Same week (0 days)" or "1 week prior (7 days)" for tables and
# panel titles, .horizon_adj() gives "same-week (0-day)" or "1-week-prior (7-day)" for
# use before "horizon" in text, and .horizon_axis() gives two-line axis labels.
.horizon_label <- function(h) { h <- as.integer(h); w <- h %/% 7L
  ifelse(h == 0L, "Same week (0 days)", sprintf("%d week%s prior (%d days)", w, ifelse(w == 1L, "", "s"), h)) }
.horizon_adj <- function(h) { h <- as.integer(h)
  ifelse(h == 0L, "same-week (0-day)", sprintf("%d-week-prior (%d-day)", h %/% 7L, h)) }
.horizon_axis <- function(h) { h <- as.integer(h)
  ifelse(h == 0L, "0\n(same week)", paste0(h, "\n(", h %/% 7L, "w prior)")) }

# Builds one daily reporting triangle for the whole record, with zeros on days with no
# cases. Each past-date nowcast trims it to its as-of date.
# The rows run to the as-of date or the latest report, whichever is later, because
# .cyc_snapshot() takes the last row as the last day of reporting.
.cyc_full_triangle <- function(dt, cfg, asof = NULL) {
  md <- as.integer(cfg$max_delay)
  w  <- dt[report_date >= reference_date]
  if (!nrow(w)) return(NULL)
  w  <- copy(w)[, delay := as.integer(report_date - reference_date)]
  agg <- w[delay <= md, .(count = sum(count)), by = .(reference_date, report_date)]
  if (!nrow(agg)) return(NULL)

  # Adds a zero row for each day with no cases. as_reporting_triangle() builds its rows
  # from the dates present, and a missing day would shorten the triangle.
  end  <- max(c(dt$reference_date, dt$report_date, if (!is.null(asof)) as.Date(asof)))
  span <- seq(min(dt$reference_date), end, by = "day")
  gap  <- setdiff(as.integer(span), as.integer(agg$reference_date))
  if (length(gap)) {
    gd  <- as.Date(gap, origin = "1970-01-01")
    agg <- rbind(agg, data.table(reference_date = gd, report_date = gd, count = 0L))
  }

  # truncate_to_delay() trims the triangle to max_delay. It stops with an error if the
  # data cover fewer delays than that.
  setorder(agg, reference_date, report_date)
  rt <- as_reporting_triangle(agg) |>
    truncate_to_delay(max_delay = md)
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
  apply_reporting_structure(
    truncate_to_row(rt_full, k), 1)
}

# Cases reported by `asof` within max_delay for each reference date, as row sums of the
# triangle the model sees.
.cyc_reported <- function(rt_full, asof) {
  snap <- .cyc_snapshot(rt_full, asof)
  if (is.null(snap)) return(data.table(reference_date = as.Date(character()), reported = numeric()))
  data.table(reference_date = as.Date(rownames(snap)),
             reported = rowSums(unclass(snap), na.rm = TRUE))
}

# The delay window is the number of most recent reference dates used to estimate the
# delay. floor() matches how baselinenowcast splits the training volume, and the package
# needs at least max_delay + 1.
.delay_window <- function(scale_factor, prop_delay, max_delay)
  pmax(as.integer(max_delay) + 1L, as.integer(floor(prop_delay * scale_factor * max_delay)))

# The model gets the training volume it asks for plus 7 days per horizon. Fewer rows
# would change the answer, and more only add run time.
.hist_rows <- function(cfg)
  as.integer(ceiling(as.numeric(cfg$scale_factor) * as.integer(cfg$max_delay))) +
  7L * length(.cyc_horizons(cfg))

# Keeps the most recent `n_rows` reference dates of a triangle, using the package's
# subset method, which keeps the triangle's class and attributes.
.trim_to_recent <- function(rt, n_rows) {
  if (is.null(rt) || nrow(rt) <= n_rows) return(rt)
  rt[seq.int(nrow(rt) - n_rows + 1L, nrow(rt)), ]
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
# bin. The evaluation and the sweep, which call this for many dates, build the
# whole-record triangle once and pass it in as `rt_full`. Otherwise it is built here.
.cyc_asof_draws <- function(dt, cfg, asof, draws_fn = .bnc_daily_draws,
                            rt_full = NULL) {
  if (is.null(rt_full)) rt_full <- .cyc_full_triangle(dt, cfg, asof)
  snap <- .cyc_snapshot(rt_full, asof)
  snap <- .trim_to_recent(snap, .hist_rows(cfg))
  if (is.null(snap) || !nrow(snap)) return(NULL)

  # The seed is cfg$seed plus the date, which gives a rerun of a date the same draws. If
  # the model call fails this returns NULL, and .why_no_nowcast() finds out why.
  # The prediction intervals come from retrospective nowcasts of the recent past. The
  # package drops any it cannot fit (with a message, not a warning) and carries on with
  # the rest, so this counts them. The draws carry attribute "retro" =
  # c(expected, used), read with .retro_counts().
  seed_i <- if (is.null(cfg$seed)) NULL else as.integer(cfg$seed) + as.integer(as.Date(asof))
  n_fail <- 0L; n_warn <- NA_integer_
  dd <- .with_seed(seed_i, tryCatch(
    withCallingHandlers(
      draws_fn(snap, draws = cfg$draws,
               scale_factor = cfg$scale_factor, prop_delay = cfg$prop_delay),
      message = function(m)
        if (grepl("Point nowcast matrix could not be generated", conditionMessage(m)))
          n_fail <<- n_fail + 1L,
      warning = function(w) {
        k <- regmatches(conditionMessage(w),
                        regexpr("(?<=Only the first )[0-9]+(?= retrospective)",
                                conditionMessage(w), perl = TRUE))
        if (length(k)) n_warn <<- as.integer(k)
      }),
    error = function(e) NULL))
  if (is.null(dd)) return(NULL)
  n_exp  <- .n_retro_expected(snap, cfg)
  # The package's own count (its warning) when it gives one, else allocated minus failed.
  n_used <- if (!is.na(n_warn)) min(n_warn, n_exp - n_fail, na.rm = TRUE) else n_exp - n_fail
  setattr(dd, "retro", c(expected = n_exp, used = as.integer(n_used)))
  dd
}

# The number of retrospective nowcasts baselinenowcast allocates to estimate the
# prediction intervals for this triangle (NA if it cannot allocate them).
.n_retro_expected <- function(snap, cfg)
  tryCatch(as.integer(allocate_reference_times(snap, scale_factor = cfg$scale_factor,
                                               prop_delay = cfg$prop_delay,
                                               validate = FALSE)$n_retrospective_nowcasts),
           error = function(e) NA_integer_)

# c(expected, used) retrospective nowcasts behind a set of draws, or NAs.
.retro_counts <- function(dd) {
  r <- attr(dd, "retro")
  if (is.null(r)) c(expected = NA_integer_, used = NA_integer_) else r
}

# For each horizon h, totals the 7 days ending h days before `asof`. Returns the cases
# reported by `asof` (from `rep`, the output of .cyc_reported()), the nowcast, its
# prediction intervals, and the 23 quantiles used for WIS, all taken from the per-draw
# 7-day totals.
.cyc_extract_horizons <- function(dd, rep, cfg, asof) {
  lv <- .pi_levels(cfg)
  q  <- c((1 - lv[1]) / 2, 1 - (1 - lv[1]) / 2,
          (1 - lv[2]) / 2, 1 - (1 - lv[2]) / 2)
  rows <- lapply(.cyc_horizons(cfg), function(h) {
    we <- asof - h
    wk <- dd[reference_date > we - 7L & reference_date <= we,
             .(total = sum(pred_count)), by = draw]
    if (!nrow(wk)) return(NULL)
    obs <- rep[reference_date > we - 7L & reference_date <= we, sum(reported)]
    # The nowcast is the median of the per-draw totals.
    out <- data.table(week_ending = we, horizon = h,
                      observed = as.integer(obs),
                      nowcast  = round(median(wk$total), 1),
                      lo_in    = quantile(wk$total, q[1], names = FALSE),
                      hi_in    = quantile(wk$total, q[2], names = FALSE),
                      lo_out   = quantile(wk$total, q[3], names = FALSE),
                      hi_out   = quantile(wk$total, q[4], names = FALSE))
    # The 23 quantiles let WIS be scored later, once the eventual total is known.
    out[, (.wis_col(.WIS_PROBS)) := as.list(quantile(wk$total, .WIS_PROBS,
                                                     names = FALSE))]
    out[]
  })
  rbindlist(rows)
}

# ---- Seasons ------------------------------------------------------------------
# cfg$season_months gives the season's first and last calendar months. A first month
# after the last, e.g. c(10, 3) for October through March, means the season crosses the
# new year. NULL means every month is in season.
.in_months <- function(m, sm)
  if (sm[1] <= sm[2]) m >= sm[1] & m <= sm[2] else m >= sm[1] | m <= sm[2]

# A 7-day window is in season if its Wednesday falls in cfg$season_months.
.in_season <- function(week_ending, cfg) {
  if (is.null(cfg$season_months)) return(rep(TRUE, length(week_ending)))
  .in_months(data.table::month(.win_wed(as.Date(week_ending))), as.integer(cfg$season_months))
}

# Each season's year starts in the middle of the off-season, as far as possible from
# both ends of the season, which keeps early and late weeks with their own season. The
# boundary is January for a season within the calendar year (May to August gives
# January) and for a year-round season.
.season_boundary <- function(cfg) {
  if (is.null(cfg$season_months)) return(1L)
  sm  <- as.integer(cfg$season_months)
  off <- (sm[1] - sm[2] - 1L) %% 12L                    # months in the off-season
  if (off == 0L) return(sm[1])
  as.integer((sm[2] - 1L + off %/% 2L + 1L) %% 12L + 1L)
}

# The season a date belongs to, named by the calendar year its in-season months begin
# (October 2025 to March 2026 is the 2025 season). season_of() takes a 7-day window's
# end and uses its Wednesday, as .in_season() does. season_of_date() takes a single day.
.season_of_date <- function(d, cfg) {
  d <- as.Date(d); b <- .season_boundary(cfg)
  first <- if (is.null(cfg$season_months)) 1L else as.integer(cfg$season_months[1])
  data.table::year(d) - (data.table::month(d) < b) + (first < b)
}
.season_of <- function(week_ending, cfg) .season_of_date(.win_wed(week_ending), cfg)

# Names a season for figures and captions, as "2025", or "2025–26" when it crosses the
# new year.
.season_label <- function(s, cfg) {
  sm <- cfg$season_months; s <- as.integer(s)
  if (!is.null(sm) && sm[1] > sm[2]) sprintf("%d–%02d", s, (s + 1L) %% 100L) else as.character(s)
}

# The week of the year (MMWR). In a season that crosses the new year, weeks after
# January 1 continue past 53 and sort in order. .week_label() undoes the shift.
.season_week <- function(week_ending, cfg) {
  wed <- .win_wed(as.Date(week_ending))
  .mmwr_week(wed) + 53L * (data.table::month(wed) < .season_boundary(cfg))
}
.week_label <- function(w) ifelse(w > 53L, w - 53L, w)

# First and last day of season s's in-season months.
.season_dates <- function(s, cfg) {
  sm <- as.integer(cfg$season_months); s <- as.integer(s)
  ey <- s + as.integer(sm[1] > sm[2])                     # the year the season ends
  c(as.Date(sprintf("%d-%02d-01", s, sm[1])),
    as.Date(sprintf("%d-%02d-01", ey + (sm[2] == 12L), sm[2] %% 12L + 1L)) - 1L)
}

# Minimum count. The same-week nowcast is withheld when fewer than
# cfg$min_obs_nowcast cases have been reported. The display and the evaluation both use
# these and withhold the same periods.
.cyc_min_count <- function(cfg) if (is.null(cfg$min_obs_nowcast)) 0L else as.integer(cfg$min_obs_nowcast)
.cyc_withheld <- function(observed, horizon, cfg) observed < .cyc_min_count(cfg) & horizon == 0L

# Relative bias in percent is the geometric mean of nowcast / eventual total, minus 1.
# A positive value means the nowcast exceeds the eventual total. Both are floored at
# 1 case, which keeps periods with a zero in the mean.
.rel_bias <- function(nowcast, eventual)
  100 * (exp(mean(log(pmax(nowcast, 1) / pmax(eventual, 1)))) - 1)

.add_season <- function(d, cfg) {
  d <- as.data.table(d)
  d[, in_season := .in_season(week_ending, cfg)]
  d[]
}

# ---- Prediction interval levels -----------------------------------------------
# Inside the code the bounds have generic names (lo_in, hi_in, lo_out, hi_out). Names
# for the levels (lo50, hi80, ...) appear only in exported tables.
.pi_levels <- function(cfg) {
  lv <- sort(as.numeric(cfg$pi_levels))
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
# Every figure uses this theme (black axes, ticks, and text). Titles and captions go in
# the text pasted with each figure. Each plotting function returns
# list(plot, title, caption, ...) with the run's dates, counts, and settings filled in,
# and print_caption() prints the title and caption.
.theme_cyc <- function(base_size = CFG$fig_font_size)
  ggplot2::theme_bw(base_size = base_size) +
  ggplot2::theme(axis.text    = ggplot2::element_text(colour = "black"),
                 axis.title   = ggplot2::element_text(colour = "black"),
                 axis.ticks   = ggplot2::element_line(colour = "black"),
                 panel.border = ggplot2::element_rect(colour = "black", fill = NA),
                 strip.background = ggplot2::element_rect(fill = "white", colour = "black"),
                 strip.text   = ggplot2::element_text(colour = "black"),
                 legend.text  = ggplot2::element_text(colour = "black"))

# Size for text drawn inside a figure (geom_text, annotate), in ggplot's millimeters,
# as a share of CFG$fig_font_size. The default matches the axis labels.
.label_size <- function(rel = 0.8) rel * CFG$fig_font_size / ggplot2::.pt

# The project's blue, for the current season and single-series figures.
.BLUE <- "#1f6cb0"

# Muted colors for past seasons, fixed by year to give a year the same color in every
# figure and every season (2025 takes the first). The current season is drawn in blue.
.YEAR_PAL <- c("#9c964a", "#b08968", "#8e7c9c", "#6f9e8f", "#c2a35a", "#7d9aa8")
.year_colors <- function(years)
  setNames(.YEAR_PAL[((2025L - as.integer(years)) %% length(.YEAR_PAL)) + 1L], as.character(years))
# Line types for past seasons, fixed by year in the same way, which tell seasons apart
# without color. The current season is solid, and "22" (dashed) is reserved for the
# nowcast.
.YEAR_LTY <- c("dotted", "dotdash", "longdash", "twodash")
.year_linetypes <- function(years)
  setNames(.YEAR_LTY[((2025L - as.integer(years)) %% length(.YEAR_LTY)) + 1L], as.character(years))

# Saves a figure as PNG at its printed size, in inches, with a white background (the
# journal requires an opaque background). max_px caps the longer side in pixels. Pass
# max_px = Inf for a figure with no pixel limit, which is then saved at cfg$fig_dpi.
save_cyc_fig <- function(file, plot, width, height, cfg = CFG, max_px = cfg$fig_max_px) {
  if (width > cfg$fig_max_width)
    stop(file, " is ", width, " inches wide, wider than cfg$fig_max_width (", cfg$fig_max_width, ").")
  dpi <- min(cfg$fig_dpi, floor(max_px / max(width, height)))
  ggplot2::ggsave(file, plot, width = width, height = height, dpi = dpi, bg = "white")
  message("Wrote ", file, " (", round(width * dpi), " x ", round(height * dpi), " pixels).")
}

.minor_ticks_guide <- function() ggplot2::guide_axis(minor.ticks = TRUE)

# Formats dates for captions and messages, e.g. "July 3, 2023". It uses month.name
# because format("%B") follows the computer's language setting.
.us_date <- function(d) { d <- as.Date(d)
  paste0(month.name[as.integer(format(d, "%m"))], " ", as.integer(format(d, "%d")), ", ",
         format(d, "%Y")) }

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

# Finds out why the model produced no draws as of `asof`. .cyc_asof_draws() returns
# NULL on failure, and this repeats the call with a few draws to get the error message.
.why_no_nowcast <- function(dt, cfg, asof, draws_fn = .bnc_daily_draws, rt_full = NULL) {
  if (is.null(rt_full)) rt_full <- .cyc_full_triangle(dt, cfg, asof)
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
  if (grepl("Errors occurred in all [0-9]+ reporting triangles", msg))
    return(paste("none of the retrospective nowcasts used for the prediction intervals",
                 "could be fit (each needs a case reported on its own diagnosis date",
                 "in its own delay window)"))
  msg
}

# Weekly bins as of `asof`, using only reports on or before that date. Bins that may be
# incomplete get a nowcast and prediction intervals from one model call. Older bins, if
# n_bins asks for them, show reported totals.
# It calls the model with only the reports available on `asof`. The cached past
# nowcasts were built from later reports.
cyc_weekly_bins <- function(dt, cfg, asof, n_bins = length(.cyc_horizons(cfg)),
                             draws_fn = .bnc_daily_draws) {
  asof     <- as.Date(asof)
  bin_ends <- asof - 7L * (0:(n_bins - 1L))                # newest first, 7 days apart
  n_recent <- min(length(.cyc_horizons(cfg)), n_bins)     # bins that may be incomplete
  settled_ends <- if (n_recent < n_bins) bin_ends[(n_recent + 1L):n_bins]
                  else as.Date(character())

  # One triangle for the model call and the reported counts.
  rt_full <- .cyc_full_triangle(dt, cfg, asof)
  rep     <- .cyc_reported(rt_full, asof)

  # ---- Recent bins, each horizon from one model call as of asof ------------
  dd <- .cyc_asof_draws(dt, cfg, asof, draws_fn, rt_full = rt_full)
  recent_dt <- data.table()
  why_none  <- NULL
  retro     <- .retro_counts(dd)
  if (is.null(dd)) {
    why_none <- .why_no_nowcast(dt, cfg, asof, draws_fn, rt_full = rt_full)
    message("No nowcast could be produced as of ", .us_date(asof), ": ",
            why_none, ".")
  } else {
    # Prediction intervals from fewer retrospective nowcasts than allocated rest on
    # less information. The point nowcast is unaffected.
    if (!anyNA(retro) && retro[["used"]] < retro[["expected"]])
      message(sprintf(paste("The prediction intervals as of %s rest on %d of %d",
                            "retrospective nowcasts; the other %d could not be fit (too",
                            "few cases reported on their own diagnosis date)."),
                      .us_date(asof), retro[["used"]], retro[["expected"]],
                      retro[["expected"]] - retro[["used"]]))
    pts <- .cyc_extract_horizons(dd, rep, cfg, asof)  # week_ending, horizon, observed, nowcast
    if (nrow(pts)) {
      pts <- .add_season(pts, cfg)               # mark in-season rows
      ap <- copy(pts)
      ap[, interval_ok := !is.na(lo_out)]
      # Minimum count (see .cyc_withheld()). This affects the display only. The
      # evaluation scores every period.
      mo <- .cyc_min_count(cfg)
      ap[, nowcast_ok := !.cyc_withheld(observed, horizon, cfg)]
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

  # ---- Older bins, with reported totals --------------------------------------
  settled_dt <- rbindlist(lapply(settled_ends, function(be) {
    obs <- rep[reference_date > be - 7L & reference_date <= be, sum(reported)]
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
  setattr(out, "retro", retro)    # c(expected, used) retrospective nowcasts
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
# `asof` and using only reports on or before it. epiyear is the season and epiweek the
# week within it (.season_week()), which lines up the seasons.
.cyc_seasonal_series <- function(dt, cfg, asof) {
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
  wk[, epiyear := .season_of(week_ending, cfg)]
  wk[, epiweek := .season_week(week_ending, cfg)]
  setorder(wk, week_ending)
  wk[]
}

# Seasonal plot. The current season is on real dates, with prior seasons overlaid by week
# of the season and the nowcast weeks dashed inside their prediction interval bands.
# Draws to the active device and returns list(plot, title, caption, data).
plot_cyc_seasonal <- function(dt, cfg, bins, asof) {
  asof <- as.Date(asof)
  wk <- .cyc_seasonal_series(dt, cfg, asof)
  if (!nrow(wk)) { message("No data for seasonal plot."); return(invisible(NULL)) }
  # The current season is the season of the as-of date's 7-day period.
  cur_year    <- .season_of(asof, cfg)
  prior_years <- sort(setdiff(unique(wk$epiyear), cur_year))
  W0          <- .season_week(asof, cfg)           # week of the as-of date's 7-day period

  # The x-axis is real dates. Prior-season weeks are placed on this season by week.
  map_x <- function(epiweek, epiyear, week_ending)
    data.table::fifelse(epiyear == cur_year, week_ending, asof + 7L * (epiweek - W0))
  wk[, plot_x := map_x(epiweek, epiyear, week_ending)]

  nc <- as.data.table(bins)[type == "nowcast"]
  if (!nrow(nc))
    stop("no nowcast was produced as of ", .us_date(asof),
         if (!is.null(attr(bins, "no_nowcast"))) paste0(": ", attr(bins, "no_nowcast")), ".")
  nc[, epiweek := .season_week(week_ending, cfg)]
  nc[, plot_x  := week_ending]                      # current season -> true dates
  nc_weeks <- nc$week_ending
  # Identical draws give a zero-width prediction interval, which is correct when no more
  # cases are expected. Periods withheld by the minimum count are dropped from the
  # nowcast series, and the figure shades them gray.
  sup_weeks <- if ("nowcast_ok" %in% names(nc)) nc[nowcast_ok %in% FALSE, week_ending] else as.Date(character())
  if ("nowcast_ok" %in% names(nc)) {
    n_guard <- nc[nowcast_ok %in% FALSE, .N]
    if (n_guard) message(sprintf(
      "%d period(s) withheld from the nowcast series (too few reported cases).", n_guard))
    nc <- nc[!(nowcast_ok %in% FALSE)]
    if (!nrow(nc)) stop("every displayed period was withheld by the minimum count; ",
                        "lower cfg$min_obs_nowcast or check the input data.")
  }

  wk[, is_nc := week_ending %in% nc_weeks]
  cur_obs <- wk[epiyear == cur_year & !is_nc]      # current season, fully reported
  cur_par <- wk[epiyear == cur_year &  is_nc]      # current season, reported-so-far (partial)
  # The reported-so-far counts for the nowcast weeks come from the bins (reports within
  # max_delay, as the model sees them) and match the nowcast and the caption.
  cur_par[as.data.table(bins)[type == "nowcast"], observed := i.observed, on = "week_ending"]
  cur_pts <- cur_par[!(week_ending %in% sup_weeks)] # the hollow points drawn
  mo  <- .cyc_min_count(cfg)
  sup <- data.table(week_ending = sup_weeks, xmin = sup_weeks - 3.5, xmax = sup_weeks + 3.5,
                    xlab = sup_weeks - 1.75, lab = sprintf("<%d reported cases (not shown)", mo))

  # The current-season line is solid through reported weeks and dashed across nowcast weeks.
  ncs <- nc[order(week_ending)]
  solid_line <- rbind(cur_obs[, .(plot_x, y = as.numeric(observed))],
                      ncs[1, .(plot_x, y = nowcast)])
  dash_line  <- ncs[, .(plot_x, y = nowcast)]

  # One color for the current season (reported, then nowcast), and muted colors for the
  # prior years.
  BLUE   <- .BLUE
  cur_lab    <- .season_label(cur_year, cfg)
  rep_lab    <- sprintf("%s reported", cur_lab)
  # The point estimate is the median of the draws, at the center of its prediction
  # intervals.
  nc_lab     <- sprintf("%s nowcast (point estimate, %s)", cur_lab, .pi_label(.pi_levels(cfg)))
  hollow_lab <- sprintf("%s reported so far, incomplete", cur_lab)
  np <- length(prior_years)
  prior_cols <- .year_colors(rev(prior_years))           # newest first
  prior_lty  <- .year_linetypes(rev(prior_years))
  # One legend lists the current-season items first, then prior years from newest.
  col_vals <- c(setNames(BLUE, rep_lab), setNames(BLUE, nc_lab),
                setNames(BLUE, hollow_lab), prior_cols)
  col_brks <- c(rep_lab, nc_lab, hollow_lab, rev(as.character(prior_years)))
  col_labs <- c(rep_lab, nc_lab, hollow_lab, .season_label(rev(prior_years), cfg))
  ov_shape <- c(NA, NA, 21, rep(NA, np))
  ov_lty   <- c("solid", "22", "blank", unname(prior_lty))   # line type per key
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
    # weeks withheld by the minimum count, shaded gray (labeled below, above the lines)
    geom_rect(data = sup, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
              fill = "grey85", inherit.aes = FALSE) +
    # prior seasons in thin muted colors and their own line types, aligned by week
    geom_line(data = wk[epiyear != cur_year],
              aes(plot_x, observed, group = epiyear, colour = factor(epiyear),
                  linetype = factor(epiyear)),
              linewidth = 0.6) +
    scale_linetype_manual(values = prior_lty, guide = "none") +
    # marker at the as-of date (the end of the most recent 7-day period)
    geom_vline(xintercept = asof, linetype = "dashed", colour = "grey55", linewidth = 0.4) +
    # nowcast prediction intervals as outer and inner bands, in the line's blue
    geom_ribbon(data = nc, aes(plot_x, ymin = lo_out, ymax = hi_out),
                fill = BLUE, alpha = 0.16) +
    geom_ribbon(data = nc, aes(plot_x, ymin = lo_in,  ymax = hi_in),
                fill = BLUE, alpha = 0.34) +
    # current season, solid through reported weeks and dashed across nowcast weeks
    geom_line(data = solid_line, aes(plot_x, y, colour = rep_lab), linewidth = 1.2) +
    geom_line(data = dash_line,  aes(plot_x, y, colour = nc_lab), linewidth = 1.2, linetype = "22") +
    # raw counts already reported for those still-incomplete weeks (hollow)
    geom_point(data = cur_pts, aes(plot_x, observed, colour = hollow_lab),
               shape = 21, fill = "white", stroke = 0.9, size = 2) +
    # the withheld week's label, read from the bottom to stay clear of the legend and the
    # as-of line
    geom_label(data = sup, aes(x = xlab, y = 0, label = lab), angle = 90, hjust = -0.05,
               size = .label_size(0.75), colour = "grey25", fill = "grey85", linewidth = 0,
               inherit.aes = FALSE) +
    scale_colour_manual(values = col_vals, breaks = col_brks, labels = col_labs, name = NULL,
                        guide = guide_legend(override.aes = list(
                          shape = ov_shape, linetype = ov_lty, fill = ov_fill))) +
    scale_x_date(breaks = maj, minor_breaks = mnr,
                 labels = paste(month.abb[as.integer(format(maj, "%m"))], format(maj, "%d")),
                 guide = .minor_ticks_guide(), expand = expansion(mult = c(0.01, 0.01))) +
    # dense y ticks for reading off counts, with 0 on the x-axis
    scale_y_continuous(n.breaks = 12, minor_breaks = waiver(),
                       expand = expansion(mult = c(0, 0.05))) +
    labs(x = sprintf("Week-ending date, %s", cur_lab),
         y = "Cases") +
    .theme_cyc() +
    theme(legend.justification = leg_jus,
          legend.background = element_rect(fill = grDevices::adjustcolor("white", 0.6), colour = NA),
          legend.key = element_rect(fill = NA, colour = NA),
          legend.key.width = unit(1.1, "cm"),   # long enough to show the dash pattern
          axis.text.x = element_text(angle = 45, hjust = 1),
          panel.grid = element_blank(),
          legend.position = "inside", legend.position.inside = leg_pos)
  print(p)
  title <- paste0("Reported and nowcast weekly ", cfg$disease, " cases among ", cfg$jurisdiction,
                  " residents by diagnosis week, using reports received through ", .us_date(asof))
  caption <- .seasonal_caption(dt, cfg, bins, asof, cur_lab)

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
  # Whole cases for reading, rounded as in the caption. The plot itself is unrounded.
  .cc <- c("cases", "lo_in", "hi_in", "lo_out", "hi_out")
  plot_data[, (.cc) := lapply(.SD, round), .SDcols = .cc]
  # Name the bound columns for the configured levels (e.g. lo50, hi80).
  pin <- .pi_names(.pi_levels(cfg))
  setnames(plot_data, names(pin), unname(pin))

  invisible(list(plot = p, title = title, caption = caption, data = plot_data[]))
}

# The seasonal figure's caption. It describes the lines and bands, gives the current
# 7-day period's numbers, and, once its eventual total is known, compares the nowcast.
.seasonal_caption <- function(dt, cfg, bins, asof, cur_lab) {
  pp <- .pi_pct(.pi_levels(cfg))
  caption <- sprintf(paste0("Lines show 7-day totals by diagnosis date for %s (thick solid line) and ",
                            "earlier seasons (see legend), aligned by week of the year. For the recent, ",
                            "still-incomplete weeks, the dashed line is the nowcast (median) with its ",
                            "%d%% and %d%% prediction intervals (PIs, darker and lighter bands), and ",
                            "hollow points are the cases reported so far (within %d days of diagnosis). ",
                            "The vertical dashed line marks the as-of date."),
                     cur_lab, pp[1], pp[2], as.integer(cfg$max_delay))
  cur <-as.data.table(bins)[type == "nowcast" & week_ending == asof]
  if (nrow(cur)) {
    caption <- paste(caption, sprintf(
      "For diagnoses in the week ending %s, %d cases had a laboratory report received by then.",
      .us_date(asof), as.integer(cur$observed)))
    caption <- paste(caption,
      if (isFALSE(cur$nowcast_ok))
        sprintf(paste0("Fewer than %d cases have been reported for this week, so it is shaded ",
                       "gray and shows neither the count nor a nowcast."),
                as.integer(cfg$min_obs_nowcast))
      else sprintf(paste0("Once all reports are in, we nowcast that about %d cases will eventually ",
                          "be reported. The %d%% PI is %d–%d cases (darker band), and the %d%% PI is ",
                          "%d–%d cases (lighter band)."),
                   round(cur$nowcast), pp[1], round(cur$lo_in), round(cur$hi_in),
                   pp[2], round(cur$lo_out), round(cur$hi_out)))
    # Once the data run eventual_days_final days past the as-of date, compares the nowcast
    # with the eventual total.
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
  caption
}

# ---- Shared with the evaluation and the parameter sweep ------------------------

# 7-day eventual totals, counting reports made up to `days` after diagnosis, for periods
# whose last day is at least `days` before the latest report. Every period is measured at
# the same age. With `asof`, only reports by that date count.
.cyc_eventual <- function(dt, cfg, days = cfg$eventual_days_final, asof = NULL) {
  if (!is.null(asof)) dt <- dt[report_date <= as.Date(asof)]
  latest <- if (is.null(asof)) max(dt$report_date) else as.Date(asof)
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
# known by the as-of date, the nowcast as of the period's last day, compared with
# that total. Writes a GIF (needs gifski) or a static grid only when asked.
# ===========================================================================

.FB_BLUE <- .BLUE; .FB_EVECOL <- "black"; .FB_REPCOL <- "grey50"
.FB_EVE  <- "eventual total"
.FB_REP  <- "reported so far"
.fb_nc_lab <- function(cfg) sprintf("nowcast (point estimate, %s)", .pi_label(.pi_levels(cfg)))

# Caption sentence naming each line and band of a flipbook panel. `days` defines the
# eventual total.
.fb_key_sentence <- function(cfg, days) {
  pp <- .pi_pct(.pi_levels(cfg))
  sprintf(paste0("In each panel, the dashed line and shaded bands are the nowcast (median) with its ",
                 "%d%% (darker) and %d%% (lighter) prediction intervals, the dotted line is the cases ",
                 "reported by that date, the solid line is the eventual total (cases reported within ",
                 "%d days of diagnosis), and the vertical dashed line marks the panel's as-of date."),
          pp[1], pp[2], as.integer(days))
}

# Flipbook legend for the eventual (black, solid), reported (gray, dotted), and nowcast
# (blue, dashed) series. The line types tell the series apart without color.
.fb_color_scale <- function(nc_lab)
  ggplot2::scale_colour_manual(
    values = c(setNames(.FB_EVECOL, .FB_EVE), setNames(.FB_REPCOL, .FB_REP), setNames(.FB_BLUE, nc_lab)),
    breaks = c(.FB_EVE, .FB_REP, nc_lab), name = NULL,
    guide = ggplot2::guide_legend(override.aes = list(linetype = c("solid", "dotted", "22"))))

# One flipbook frame. `b` holds the bins as of `asof`, already clipped to the window.
.cyc_flipbook_frame_plot <- function(asof, b, eventual, xlim, ylim, nc_lab) {
  asof <- as.Date(asof); b <- as.data.table(b); nc <- b[type == "nowcast"]
  wt <- seq(xlim[2], xlim[1], by = -7L)                    # every week-ending in the window
  p <- ggplot() +
    geom_line(data = eventual, aes(week_ending, eventual, colour = .FB_EVE), linewidth = 0.9) +
    geom_point(data = eventual, aes(week_ending, eventual), colour = .FB_EVECOL, size = 1, show.legend = FALSE)
  if (nrow(nc)) p <- p +
    geom_ribbon(data = nc, aes(week_ending, ymin = lo_out, ymax = hi_out), fill = .FB_BLUE, alpha = 0.15) +
    geom_ribbon(data = nc, aes(week_ending, ymin = lo_in,  ymax = hi_in),  fill = .FB_BLUE, alpha = 0.30)
  p <- p + geom_line(data = b, aes(week_ending, observed, colour = .FB_REP), linewidth = 1.1,
                     linetype = "dotted")
  if (nrow(nc)) p <- p +
    geom_line(data = nc, aes(week_ending, nowcast, colour = nc_lab), linewidth = 1.1, linetype = "22")
  p +
    geom_vline(xintercept = asof, linetype = "dashed", colour = "grey55", linewidth = 0.4) +
    # Each frame names its as-of date, since an animation frame has no caption beside it.
    annotate("text", x = asof, y = Inf, label = sprintf("as of %s", format(asof, "%m/%d/%y")),
             hjust = 1.05, vjust = 1.5, size = 4) +
    .fb_color_scale(nc_lab) +
    scale_x_date(breaks = wt, labels = function(x) format(x, "%m/%d"), limits = xlim) +
    scale_y_continuous(limits = ylim, n.breaks = 10, expand = expansion(mult = c(0, 0.05))) +
    labs(x = "Week-ending of diagnosis", y = "Cases") +
    .theme_cyc(base_size = 15) +
    theme(panel.grid = element_blank(), legend.position = "bottom",
          legend.key.width = unit(1.1, "cm"),
          axis.text.x = element_text(angle = 45, hjust = 1, size = 10))
}

# Static small-multiples grid, one panel per as-of date. `frames` holds each date's bins.
.cyc_flipbook_grid_plot <- function(asof_dates, frames, eventual, xlim, ylim, nc_lab) {
  allf <- rbindlist(Map(function(a, b) copy(b)[, asof := a], asof_dates, frames))
  tr   <- rbindlist(lapply(asof_dates, function(a) copy(eventual)[, asof := a]))
  lv <- format(sort(unique(allf$asof)), "%m/%d/%y")
  allf[, asof_lab := factor(format(asof, "%m/%d/%y"), levels = lv)]
  tr[,   asof_lab := factor(format(asof, "%m/%d/%y"), levels = lv)]
  nc <- allf[type == "nowcast"]
  wt  <- seq(xlim[2], xlim[1], by = -7L)                   # weekly grid
  maj <- rev(wt[seq(1L, length(wt), by = 3L)])             # label every 3rd week
  ggplot() +
    geom_line(data = tr, aes(week_ending, eventual, colour = .FB_EVE), linewidth = 0.8) +
    geom_ribbon(data = nc, aes(week_ending, ymin = lo_out, ymax = hi_out), fill = .FB_BLUE, alpha = 0.15) +
    geom_ribbon(data = nc, aes(week_ending, ymin = lo_in,  ymax = hi_in),  fill = .FB_BLUE, alpha = 0.30) +
    geom_line(data = allf, aes(week_ending, observed, colour = .FB_REP), linewidth = 0.8,
              linetype = "dotted") +
    geom_line(data = nc, aes(week_ending, nowcast, colour = nc_lab), linewidth = 0.8, linetype = "22") +
    geom_vline(data = unique(allf[, .(asof, asof_lab)]), aes(xintercept = asof),
               linetype = "dashed", colour = "grey60", linewidth = 0.3) +
    facet_wrap(~ asof_lab) +
    .fb_color_scale(nc_lab) +
    scale_x_date(breaks = maj, minor_breaks = wt, labels = function(x) format(x, "%m/%d"),
                 limits = xlim, guide = .minor_ticks_guide()) +
    scale_y_continuous(limits = ylim, n.breaks = 8, expand = expansion(mult = c(0, 0.05))) +
    labs(x = NULL, y = "Cases") +
    .theme_cyc() +
    theme(panel.grid = element_blank(), legend.position = "bottom",
          legend.key.width = unit(1.1, "cm"),
          axis.text.x = element_text(angle = 45, hjust = 1))
}

# Writes the frames as a GIF (for screens) and the grid as a PNG at its printed size,
# each only when its file is given. max_px is passed to save_cyc_fig().
.write_flipbook <- function(plots, grid, gif_file, grid_file, fps, cfg, max_px, what = "flipbook") {
  if (!is.null(gif_file)) {
    if (requireNamespace("gifski", quietly = TRUE)) {
      tmp <- file.path(tempdir(), sprintf("cycfb_%02d.png", seq_along(plots)))
      for (i in seq_along(plots))
        ggplot2::ggsave(tmp[i], plots[[i]], width = 8, height = 4.5, dpi = 120, bg = "white")
      gifski::gifski(tmp, gif_file, width = 960, height = 540, delay = 1 / fps, progress = FALSE)
      message("Wrote ", what, " GIF: ", gif_file)
    } else message("`gifski` not installed; skipping GIF (install.packages('gifski')).")
  }
  if (!is.null(grid_file)) save_cyc_fig(grid_file, grid, 6.5, 4.5, cfg, max_px)
}

# Builds the flipbook over `n_frames` consecutive 7-day periods. The most recent ends
# cfg$max_delay days before the as-of date, which makes every period's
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
  if (isTRUE(save_gif)  && is.null(gif_file))  gif_file  <- sprintf("flipbook_%s.gif", stamp)
  if (isTRUE(save_grid) && is.null(grid_file)) grid_file <- sprintf("flipbook_grid_%s.png", stamp)
  days       <- as.integer(cfg$max_delay)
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
  eventual <- .cyc_eventual(dt, cfg, days, asof_now)[week_ending %in% seq(xlim[1], xlim[2], by = 7L)]

  frames <- lapply(asof_dates, function(a)
    as.data.table(cyc_weekly_bins(dt, cfg, asof = a, n_bins = n_weeks_show,
                                   draws_fn = draws_fn))[week_ending >= xlim[1] & week_ending <= xlim[2]])
  ymax <- max(eventual$eventual, unlist(lapply(frames, function(b) b[type == "nowcast", hi_out])), na.rm = TRUE)
  ylim <- c(0, ymax * 1.05)
  nc_lab <- .fb_nc_lab(cfg)                        # legend label carries the prediction interval levels

  plots <- Map(function(a, b) .cyc_flipbook_frame_plot(a, b, eventual, xlim, ylim, nc_lab),
               asof_dates, frames)

  grid <- .cyc_flipbook_grid_plot(asof_dates, frames, eventual, xlim, ylim, nc_lab)

  .write_flipbook(plots, grid, gif_file, grid_file, fps, cfg, cfg$fig_max_px)
  title <- sprintf(paste0("Nowcasts of weekly %s cases among %s residents for recent periods with at ",
                          "least %d days elapsed"), cfg$disease, cfg$jurisdiction, days)
  n_word <- if (n_frames <= 10) c("one", "two", "three", "four", "five", "six", "seven",
                                  "eight", "nine", "ten")[n_frames] else as.character(n_frames)
  caption <- paste(sprintf(paste0("Each panel shows the nowcast as of the last day of one of %s ",
                                  "consecutive 7-day periods (the panel label). The most recent ends %s, ",
                                  "%d days before the %s as-of date, so every period's eventual total was ",
                                  "known by then."),
                           n_word, .us_date(max(asof_dates)), days, .us_date(asof_now)),
                   .fb_key_sentence(cfg, days))
  # `plot` is the static grid of all frames. `plots` holds the frames, for paging or the
  # animations.
  invisible(list(plot = grid, title = title, caption = caption, plots = plots, asof_dates = asof_dates,
                 eventual = eventual, xlim = xlim, ylim = ylim))
}

# ===========================================================================
# RUN  -- run everything above once, then the steps in order: the data, the nowcast,
# the seasonal figure, and the flipbook. The routine run does this daily in season.
# Commented-out code lines are optional steps, such as saving a figure. Uncomment one to
# run it.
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
                    nowcast = round(nowcast), lo_in = round(lo_in), hi_in = round(hi_in),
                    lo_out = round(lo_out), hi_out = round(hi_out))]   # whole cases
  setnames(cyc_out, names(.pi_names(.pi_levels(CFG))), unname(.pi_names(.pi_levels(CFG))))
  print(cyc_out)

  ## ---- Step 3: seasonal figure ------------------------------------------------
  # Reported weekly counts compared with prior years, plus the nowcast and its
  # prediction intervals for the recent, still-incomplete weeks. Returns the plot, its
  # title and caption, and a table of what is plotted.
  fig <- plot_cyc_seasonal(dt_cyc, CFG, bins, asof = asof_now)
  print_caption(fig)             # title and caption to paste with the figure
  cyc_plot_data <- fig$data
  print(cyc_plot_data)
  # View(cyc_plot_data)           # opens the table in a viewer
  # save_cyc_fig("seasonal_nowcast.png", fig$plot, width = 6.5, height = 4)
}

## ---- Step 4: performance flipbook ---------------------------------------------
# The nowcast for each of the six most recent periods whose eventual totals are known
# by the as-of date (one model call per frame).
fb <- make_cyc_flipbook(dt_cyc, CFG)
fb$plot                                # static small-multiples (all frames)
print_caption(fb)
# for (p in fb$plots) print(p)         # page through the frames
# To save files with default names and dates (a past-date run writes
# flipbook_retro_<asof>.gif, and the GIF needs gifski):
# make_cyc_flipbook(dt_cyc, CFG, save_gif = TRUE, save_grid = TRUE)
