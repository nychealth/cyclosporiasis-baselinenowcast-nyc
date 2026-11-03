# =============================================================================
# Evaluation of the nowcast. Rebuilds the nowcast for each past
# as-of date from the reports available then, saves these in a cache, and scores them
# against the eventual totals. Run it before the season on the training seasons and
# after the season on the holdout season.
#
# Uses the settings, functions, and data loaded by nowcast.R. Run that file first.
# =============================================================================

if (!exists("CFG") || !exists(".cyc_asof_draws"))
  stop("Run nowcast.R first: this script uses its settings and functions.")
suppressWarnings(suppressMessages({ library(scoringutils); library(patchwork) }))

# ---------------------------------------------------------------------------
# FUNCTIONS
# ---------------------------------------------------------------------------

# Past nowcasts. For each past as-of date, one model call gives every horizon as the
# display would have shown it then. Stores the weekday of the as-of date.
# validate_cyc() converts it to the run day.
# Returns list(history, asof_status). asof_status has one row per as-of date attempted:
# whether a nowcast was made, why not if it failed, and how many of the retrospective
# nowcasts allocated for the prediction intervals could be fit. A failed date has no
# rows in history, so its weeks go unscored at that horizon.
.cyc_horizon_history <- function(dt, cfg, draws_fn = .bnc_daily_draws) {
  md <- cfg$max_delay; sf <- cfg$scale_factor
  # The first as-of date with enough history to nowcast.
  hist_days <- (sf + 1L) * md + 7L * length(.cyc_horizons(cfg))
  first <- min(dt$reference_date) + hist_days
  last  <- max(dt$report_date)
  asof_dates <- seq(as.Date(first), as.Date(last), by = "day")
  message(sprintf("Reconstructing past nowcasts over %d as-of dates (%s to %s)...",
                  length(asof_dates), min(asof_dates), max(asof_dates)))
  rt_full <- .cyc_full_triangle(dt, cfg)     # built once and trimmed to each as-of date
  status <- vector("list", length(asof_dates))
  out <- lapply(seq_along(asof_dates), function(i) {
    a  <- as.Date(asof_dates[i], origin = "1970-01-01")
    dd <- .cyc_asof_draws(dt, cfg, a, draws_fn, rt_full = rt_full)
    if (is.null(dd)) {
      snap <- .trim_to_recent(.cyc_snapshot(rt_full, a), .hist_rows(cfg))
      status[[i]] <<- data.table(
        asof = a, nowcast_made = FALSE,
        n_retro_expected = if (is.null(snap)) NA_integer_ else .n_retro_expected(snap, cfg),
        n_retro_used = 0L,
        reason = .why_no_nowcast(dt, cfg, a, draws_fn, rt_full = rt_full))
      return(NULL)
    }
    r <- .retro_counts(dd)
    status[[i]] <<- data.table(asof = a, nowcast_made = TRUE,
                               n_retro_expected = as.integer(r[["expected"]]),
                               n_retro_used = as.integer(r[["used"]]),
                               reason = NA_character_)
    hh <- .cyc_extract_horizons(dd, .cyc_reported(rt_full, a), cfg, a)
    if (!nrow(hh)) return(NULL)
    hh[, `:=`(asof = a, asof_wday = as.integer(format(a, "%w")),
              n_retro_expected = as.integer(r[["expected"]]),
              n_retro_used = as.integer(r[["used"]]))]
    hh
  })
  st <- rbindlist(status)
  st[, `:=`(season = .season_of_date(asof, cfg), in_season = .in_season(asof, cfg))]
  setcolorder(st, c("asof", "season", "in_season"))
  list(history = rbindlist(out), asof_status = st)
}

# ---- Nowcast status by as-of date ------------------------------------------------
# From fit$asof_status (get_cyc_fit()). One row per season and calendar month: the as-of
# dates attempted, those with no nowcast, those whose prediction intervals rest on fewer
# retrospective nowcasts than allocated, and the fewest and median used. season_only
# keeps in-season as-of dates.
nowcast_status_table <- function(fit, cfg = CFG, years = NULL, season_only = TRUE) {
  st <- as.data.table(fit$asof_status)
  if (!nrow(st)) stop("fit has no asof_status; rebuild it with get_cyc_fit(rebuild = TRUE).")
  if (season_only) st <- st[(in_season)]
  if (!is.null(years)) st <- st[season %in% years]
  out <- st[, .(asof_dates        = .N,
                no_nowcast        = sum(!nowcast_made),
                fewer_retro       = sum(nowcast_made & n_retro_used < n_retro_expected),
                retro_allocated   = if (all(is.na(n_retro_expected))) NA_integer_ else max(n_retro_expected, na.rm = TRUE),
                retro_used_min    = if (any(nowcast_made)) min(n_retro_used[nowcast_made]) else NA_integer_,
                retro_used_median = if (any(nowcast_made)) as.numeric(median(n_retro_used[nowcast_made])) else NA_real_,
                first_failed      = sort(asof[!nowcast_made])[1],   # NA when none failed
                last_failed       = rev(sort(asof[!nowcast_made]))[1]),
            by = .(season, month = month.abb[data.table::month(asof)], m = data.table::month(asof))]
  setorder(out, season, m)[, m := NULL][]
}

# The as-of dates with no nowcast or with fewer retrospective nowcasts than allocated,
# with the reason for each failure.
nowcast_status_detail <- function(fit, cfg = CFG, years = NULL, season_only = TRUE) {
  st <- as.data.table(fit$asof_status)
  if (season_only) st <- st[(in_season)]
  if (!is.null(years)) st <- st[season %in% years]
  st[!(nowcast_made) | n_retro_used < n_retro_expected]
}

# Figure: retrospective nowcasts used for the prediction intervals on each as-of date, one
# panel per season, with as-of dates that produced no nowcast marked at the baseline. The
# dashed line is the number allocated.
plot_nowcast_status <- function(fit, cfg = CFG, years = NULL, season_only = TRUE) {
  st <- as.data.table(fit$asof_status)
  if (season_only) st <- st[(in_season)]
  if (!is.null(years)) st <- st[season %in% years]
  if (!nrow(st)) stop("no as-of dates to show.")
  st[, status := factor(fifelse(!nowcast_made, "No nowcast",
                         fifelse(n_retro_used < n_retro_expected, "Fewer than allocated",
                                 "All allocated")),
                        levels = c("All allocated", "Fewer than allocated", "No nowcast"))]
  st[, season_lab := .season_label(season, cfg)]
  n_alloc <- max(st$n_retro_expected, na.rm = TRUE)
  cols <- c("All allocated" = .BLUE, "Fewer than allocated" = "#c2a35a", "No nowcast" = "#b2182b")
  p <- ggplot(st, aes(asof, n_retro_used)) +
    geom_hline(yintercept = n_alloc, linetype = "22", colour = "grey40", linewidth = 0.4) +
    geom_col(data = st[(nowcast_made)], aes(fill = status), width = 0.8) +
    geom_point(data = st[!(nowcast_made)], aes(y = 0, colour = status),
               shape = 4, size = 1.6, stroke = 0.8) +
    scale_fill_manual(values = cols[1:2], name = NULL) +
    scale_colour_manual(values = cols, name = NULL) +
    facet_wrap(~ season_lab, ncol = 1, scales = "free_x") +
    scale_x_date(date_labels = "%b %d", guide = .minor_ticks_guide()) +
    scale_y_continuous(limits = c(0, n_alloc), expand = expansion(mult = c(0.03, 0.05))) +
    labs(x = "As-of date", y = "Retrospective nowcasts used") +
    guides(fill = guide_legend(order = 1), colour = guide_legend(order = 2)) +
    .theme_cyc() + theme(legend.position = "top")
  nf <- st[!(nowcast_made), .N, by = season_lab]
  nf_txt <- if (nrow(nf)) paste(sprintf("%s, %d", nf$season_lab, nf$N), collapse = "; ") else "none"
  list(plot = p,
       title = sprintf("Retrospective nowcasts behind each day's prediction intervals, %s",
                       paste(range(st$season), collapse = "–")),
       caption = sprintf(paste(
         "Each bar is one as-of date%s. baselinenowcast estimates the prediction intervals",
         "from %d retrospective nowcasts of the recent past (dashed line) and drops any it",
         "cannot fit, which happens when too few cases in that nowcast's delay window were",
         "reported on their own diagnosis date. Gold bars rest on fewer than %d. A red cross",
         "marks a date with no nowcast at all. As-of dates with no nowcast, by season: %s.",
         "The first as-of date shown, %s, is the first with enough past data for the model."),
         if (season_only) " in season" else "", n_alloc, n_alloc, nf_txt, .us_date(min(st$asof))),
       data = st)
}

# WIS (Bracher et al. 2021) and its parts from scoringutils, one row per value of y.
# Dispersion is the prediction interval width. Over-prediction and under-prediction
# measure how far the eventual total falls below or above the prediction intervals.
# Coverage is computed from the stored bounds at CFG$pi_levels (50% and 80%), since
# scoringutils defaults to 50% and 90%.
# log = TRUE scores log(x + 1), using scoringutils' log_shift. Quiet and busy weeks are
# then judged by relative error.
.wis_scoringutils <- function(y, q, log = FALSE) {
  q  <- as.data.table(q)
  qc <- grep("^q[0-9]{3}$", names(q), value = TRUE)
  # Long format. unlist() goes column by column, which requires row_id to vary fastest.
  long <- data.table(row_id         = rep(seq_along(y), times = length(qc)),
                     observed       = rep(as.numeric(y), times = length(qc)),
                     quantile_level = rep(as.numeric(substring(qc, 2)) / 1000, each = length(y)),
                     predicted      = as.numeric(unlist(q[, qc, with = FALSE], use.names = FALSE)))
  fc <- as_forecast_quantile(long, forecast_unit = "row_id",
          observed = "observed", predicted = "predicted", quantile_level = "quantile_level")
  if (isTRUE(log))
    fc <- transform_forecasts(fc, fun = log_shift, offset = 1)
  s  <- as.data.table(score(fc))
  if (isTRUE(log)) s <- s[scale == "log"]
  setorder(s, row_id)
  if (nrow(s) != length(y))
    stop("scoringutils returned ", nrow(s), " scores for ", length(y), " rows.")
  s[, .(dispersion, overprediction, underprediction, wis)]
}

# Scores the past nowcasts by horizon, run weekday, season, and reported count.
# `years` gives the seasons to score, e.g. CFG$train_years. Daily as-of dates overlap,
# which leaves coverage unbiased but makes it look more precise than it is.
# season_only = TRUE limits the tables to in-season periods.
# `standard` is "provisional" (the default, max_delay days) or "final" (eventual_days_final
# days). Only weeks at least that old are scored.
validate_cyc <- function(fit_history, cfg, years,
                         levels = .pi_levels(cfg),
                         season_months = cfg$season_months, season_only = FALSE,
                         standard = c("provisional", "final")) {
  standard <- match.arg(standard)
  lv <- .pi_levels(list(pi_levels = levels)); p <- .pi_pct(lv)
  d <- as.data.table(copy(fit_history))
  if (standard == "provisional") {
    if (!"eventual_provisional" %in% names(d))
      stop("fit_history has no eventual_provisional column; rebuild the cache with the current code.")
    d[, eventual := eventual_provisional]
  }
  # A median nowcast of 0 is a prediction and is scored. Relative bias floors both values
  # at 1 (.rel_bias()).
  d <- d[is.finite(nowcast) & is.finite(eventual)]
  d <- .add_season(d, list(season_months = season_months))   # mark in-season rows
  d[, epiyear := .season_of(week_ending, list(season_months = season_months))]   # season of each week
  # Score every period in those seasons, including those the display withholds.
  test <- copy(d[epiyear %in% years])
  if (!nrow(test)) stop("no scored nowcasts in years ", paste(years, collapse = ", "), ".")
  test[, `:=`(cover_in  = as.integer(eventual >= lo_in  & eventual <= hi_in),
              cover_out = as.integer(eventual >= lo_out & eventual <= hi_out))]
  sm <- if (is.null(season_months)) NULL else as.integer(season_months)
  # WIS on the weekly total equals WIS on the cases still to come, because the outcome
  # and the forecast both shift by the same known `observed`.
  .q <- test[, .SD, .SDcols = patterns("^q[0-9]{3}$")]
  wc <- .wis_scoringutils(test$eventual, .q)
  test[, `:=`(dispersion = wc$dispersion, overprediction = wc$overprediction,
              underprediction = wc$underprediction, wis = wc$wis,
              wis_log = .wis_scoringutils(test$eventual, .q, log = TRUE)$wis)]

  nm_in <- sprintf("cover%d_pct", p[1]); nm_out <- sprintf("cover%d_pct", p[2])

  # ---- Run-day diagnostics at the same-week horizon, in season ---------------
  # Whether the run day changes how complete the week looks and how good the nowcast is.
  # bias_pct is .rel_bias(). mae is in cases.
  we    <- test[horizon == 0]
  wscope <- if (any(we$in_season)) "in-season" else "all"
  if (wscope == "in-season") we <- we[in_season == TRUE]
  by_weekday_error <- we[, .(
      n                = .N,
      completeness_pct = round(100 * mean(observed / pmax(eventual, 1)), 1),
      wis              = round(mean(wis), 2),
      bias_pct         = round(.rel_bias(nowcast, eventual), 1),
      mae              = round(mean(abs(nowcast - eventual)), 2)),
    by = asof_wday][order(asof_wday)]
  # Labeled by run day (the day after the as-of date). The cache stores the as-of
  # weekday.
  by_weekday_error[, weekday := factor(.DOW7[(asof_wday + 1L) %% 7L + 1L], levels = .DOW7)]
  by_weekday_error[, scope := wscope]
  by_weekday_error <- by_weekday_error[,
    .(weekday, n, completeness_pct, wis, bias_pct, mae, scope)]

  scored <- if (isTRUE(season_only)) test[in_season == TRUE] else test
  if (isTRUE(season_only) && !nrow(scored))
    stop("season_only = TRUE but no scored periods fall inside the season window (season_months).")

  # By horizon, completeness (observed / eventual total) and the cases still to come,
  # actual and predicted. If inc_pred is well below inc_actual, the delay estimate
  # overstates completeness. n_withheld counts periods the display would withhold,
  # which are still scored.
  .mo <- .cyc_min_count(cfg)
  scored[, .withheld := .cyc_withheld(observed, horizon, cfg)]   # as in the display
  by_horizon <- scored[, .(n = .N,
                           ci = round(100 * mean(cover_in),  1),
                           co = round(100 * mean(cover_out), 1),
                           completeness_pct = round(100 * mean(observed / pmax(eventual, 1)), 1),
                           inc_actual = round(mean(eventual - observed), 2),
                           inc_pred   = round(mean(pmax(nowcast - observed, 0)), 2),
                           n_withheld = sum(.withheld)),
                       by = horizon][order(horizon)]

  # The same coverage for each season. Pooling can hide a season that differs from the
  # rest.
  by_year_horizon <- scored[, .(n = .N,
                                ci = round(100 * mean(cover_in),  1),
                                co = round(100 * mean(cover_out), 1)),
                            by = .(epiyear, horizon)][order(epiyear, horizon)]

  # Same week, by cases reported by the as-of date, in bands of 5 with the minimum count
  # always a band edge. Shows whether the withheld nowcasts are worse, by comparing the
  # nowcast's error with the error of the reported count alone.
  h0 <- scored[horizon == 0L]
  by_reported_band <- data.table()
  if (nrow(h0)) {
    edges <- .band_edges(.mo)
    upper <- c(edges[-1] - 1L, NA)
    labs  <- ifelse(is.na(upper), paste0(edges, "+"),
                    ifelse(upper == edges, as.character(edges), paste0(edges, "-", upper)))
    h0[, band := factor(labs[findInterval(observed, edges)], levels = labs)]
    by_reported_band <- h0[, .(
        n              = .N,
        withheld       = edges[as.integer(band[1])] < .mo,
        median_eventual = as.numeric(median(eventual)),
        ci             = round(100 * mean(cover_in),  1),
        co             = round(100 * mean(cover_out), 1),
        bias_pct       = round(.rel_bias(nowcast, eventual), 1),
        mae_nowcast    = round(mean(abs(nowcast - eventual)), 2),
        mae_reported   = round(mean(abs(observed - eventual)), 2),
        rel_wis        = round(mean(wis / pmax(eventual, 1)), 2),
        width80        = round(mean(hi_out - lo_out), 1)),
      by = band][order(band)]
  }
  # Coverage columns are named for the configured levels (e.g. cover80_pct).
  for (t in list(by_horizon, by_year_horizon, by_reported_band))
    if (nrow(t)) setnames(t, c("ci", "co"), c(nm_in, nm_out))

  wis <- scored[, .(n = .N,
                    wis             = round(mean(wis), 2),
                    dispersion      = round(mean(dispersion), 2),
                    overprediction  = round(mean(overprediction), 2),
                    underprediction = round(mean(underprediction), 2)),
                by = horizon][order(horizon)]
  # The diagnosis dates and as-of dates scored, for figure captions.
  eval_period <- data.table(
    diag_from = min(scored$week_ending) - 6L, diag_to = max(scored$week_ending),
    asof_from = min(scored$asof),             asof_to = max(scored$asof),
    n_weeks   = uniqueN(scored$week_ending),  n_asof  = uniqueN(scored$asof),
    season_only   = isTRUE(season_only),
    season_months = if (is.null(sm)) NA_character_ else sprintf("%s-%s", month.abb[sm[1]], month.abb[sm[2]]))
  list(by_horizon  = by_horizon,
       by_year_horizon = by_year_horizon,
       # One row per scored nowcast (as-of date by horizon), for scores over time.
       scores      = scored[, .(asof, week_ending, horizon, epiyear, observed, nowcast, eventual,
                                lo_out, hi_out, wis, wis_log)],
       by_reported_band = by_reported_band,
       by_weekday_error = by_weekday_error,
       wis         = wis,
       eval_period = eval_period,
       levels      = lv,
       seasons     = list(season_months = sm),     # for season names in figures
       standard    = list(type = standard, days = if (standard == "final") cfg$eventual_days_final
                                              else cfg$max_delay))
}

# Caption sentence giving the range of diagnosis dates scored. The windows overlap,
# which would make a count of weeks misleading.
.eval_scope <- function(val) {
  ep <- val$eval_period
  if (is.null(ep)) return("")
  sprintf("Diagnosis dates %s to %s%s%s.",
          .us_date(ep$diag_from),
          .us_date(ep$diag_to),
          if (isTRUE(ep$season_only)) ", in season" else "",
          if (!is.null(val$standard$days))
            sprintf(", scored against the cases reported within %d days of diagnosis", val$standard$days) else "")
}

# Prints a table with tabs between columns, for pasting into Word. For example, run
# for_word(reported_band_table(val)), paste, then use Insert > Table > Convert Text to
# Table.
for_word <- function(x, digits = 2) {
  x <- as.data.frame(x, check.names = FALSE)
  num <- vapply(x, is.numeric, logical(1))
  x[num] <- lapply(x[num], function(v) format(round(v, digits), trim = TRUE))
  cat(paste(names(x), collapse = "\t"), "\n", sep = "")
  for (i in seq_len(nrow(x)))
    cat(paste(trimws(as.character(unlist(x[i, ], use.names = FALSE))),
              collapse = "\t"), "\n", sep = "")
  invisible(x)
}

# Lower edges of the reported-count bands, every 5 cases, with the minimum count `mo`
# always an edge. Used by validate_cyc() and summary_numbers().
.band_edges <- function(mo) sort(unique(c(seq(0L, 20L, by = 5L), if (mo > 0L) mo)))

# ---- Reported-band table, validate_cyc()$by_reported_band formatted for the report.
reported_band_table <- function(val) {
  b <- as.data.table(val$by_reported_band)
  if (!nrow(b)) return(data.frame())
  p <- .pi_pct(.pi_levels(list(pi_levels = val$levels)))
  out <- data.frame(
    `Cases reported by the as-of date` = as.character(b$band),
    `Same-week nowcasts (n)`           = as.character(b$n),
    `Withheld by the display`          = ifelse(b$withheld, "Yes", "No"),
    `Median eventual total`            = format(b$median_eventual),
    a = sprintf("%.1f%%", b[[sprintf("cover%d_pct", p[1])]]),
    c = sprintf("%.1f%%", b[[sprintf("cover%d_pct", p[2])]]),
    `Nowcast bias`                     = sprintf("%+.0f%%", b$bias_pct),
    `Mean absolute error, nowcast (cases)`        = sprintf("%.1f", b$mae_nowcast),
    `Mean absolute error, reported count (cases)` = sprintf("%.1f", b$mae_reported),
    `Mean WIS / eventual total`        = sprintf("%.2f", b$rel_wis),
    w = sprintf("%.1f", b$width80),
    check.names = FALSE, stringsAsFactors = FALSE)
  names(out)[5:6] <- sprintf("%d%% prediction interval coverage (target ~%d%%)", p, p)
  names(out)[11]  <- sprintf("Mean %d%% prediction interval width (cases)", p[2])
  out
}

# ---- Coverage figure, showing coverage by horizon against the targets (dashed), pooled
# (thick) and for each season (thin, when val spans more than one). Above target means
# the prediction intervals are wider than needed, and below means they are too narrow.
plot_validation <- function(val) {   # levels come from val (what was validated)
  bh  <- as.data.table(val$by_horizon)[order(horizon)]
  pc  <- .pi_pct(.pi_levels(list(pi_levels = val$levels)))
  lab <- sprintf("%d%% prediction interval", pc)
  long <- rbind(
    data.table(horizon = bh$horizon, level = lab[1], coverage = bh[[sprintf("cover%d_pct", pc[1])]]),
    data.table(horizon = bh$horizon, level = lab[2], coverage = bh[[sprintf("cover%d_pct", pc[2])]]))
  long[, level := factor(level, levels = lab)]
  n_missing <- sum(is.na(long$coverage))
  long <- long[!is.na(coverage)]          # the caption notes any dropped horizon
  # Per-season lines, when there is more than one season to compare.
  yl <- NULL
  if (!is.null(val$by_year_horizon) && data.table::uniqueN(val$by_year_horizon$epiyear) > 1L) {
    by <- as.data.table(val$by_year_horizon)
    yl <- rbind(
      data.table(epiyear = by$epiyear, horizon = by$horizon, level = lab[1], coverage = by[[sprintf("cover%d_pct", pc[1])]]),
      data.table(epiyear = by$epiyear, horizon = by$horizon, level = lab[2], coverage = by[[sprintf("cover%d_pct", pc[2])]]))
    yl[, level := factor(level, levels = lab)]
    yl <- yl[!is.na(coverage)]
  }
  ymin <- min(c(long$coverage, yl$coverage))
  # The pooled line is thick, solid, and black, and each season takes its fixed color and
  # line type, newest first in the legend.
  POOL <- "All seasons"
  long[, series := POOL]
  yrs  <- if (is.null(yl)) character() else as.character(sort(unique(yl$epiyear), decreasing = TRUE))
  if (!is.null(yl)) yl[, series := as.character(epiyear)]
  cols <- c(setNames("black", POOL), .year_colors(yrs))
  ltys <- c(setNames("solid", POOL), .year_linetypes(yrs))
  labs_s <- c(POOL, .season_label(yrs, val$seasons))
  nom  <- data.table(level = factor(lab, levels = lab), y = pc)
  p <- ggplot(long, aes(horizon, coverage, colour = series, linetype = series)) +
    geom_hline(data = nom, aes(yintercept = y), colour = "grey45", linetype = "dashed",
               linewidth = 0.4) +
    geom_text(data = nom, aes(x = max(long$horizon), y = y, label = "target"), colour = "grey30",
              vjust = 1.5, hjust = 1, size = .label_size(), inherit.aes = FALSE)
  if (!is.null(yl))
    p <- p + geom_line(data = yl, aes(group = series), linewidth = 0.6)
  p <- p +
    geom_line(linewidth = 1.1) +
    geom_point(size = 2.2) +
    geom_text(aes(label = sprintf("%.0f%%", coverage)), colour = "grey15", vjust = -1.0, size = .label_size(),
              show.legend = FALSE) +
    facet_wrap(~ level, nrow = 1) +
    scale_colour_manual(values = cols, breaks = names(cols), labels = labs_s, name = NULL,
                        guide = if (length(yrs)) guide_legend(override.aes = list(
                          linewidth = c(1.1, rep(0.6, length(yrs))), shape = c(16, rep(NA, length(yrs)))))
                                else "none") +
    scale_linetype_manual(values = ltys, breaks = names(ltys), labels = labs_s, name = NULL,
                          guide = if (length(yrs)) "legend" else "none") +
    # Days only. The two-line labels (same week, 1w prior) are too wide for four to a
    # half-width panel, and the WIS panel below in the combined figure carries them.
    scale_x_continuous(breaks = sort(unique(long$horizon)),
                       expand = ggplot2::expansion(mult = c(0.1, 0.1))) +
    # Headroom above 100 for the percentage labels.
    scale_y_continuous(breaks = sort(unique(c(pc, seq(50, 100, 10)))),
                       limits = c(min(pc[1] - 5, floor(ymin / 5) * 5), 110)) +
    labs(x = "Horizon (days before the as-of date)",
         y = "Coverage (%)") +
    .theme_cyc() +
    # One-row legend above the panels, at the right, as in the season review.
    theme(panel.grid.minor = element_blank(), panel.spacing.x = unit(1.5, "lines"),
          legend.position = "top", legend.justification = "right",
          legend.direction = "horizontal", legend.margin = margin(0, 0, 0, 0),
          legend.key.width = unit(1.1, "cm"))   # long enough to show each line type
  title <- "Prediction interval coverage by horizon"
  # `body` is the caption without the evaluation period, for the combined figure.
  body <- paste0(sprintf("Share of 7-day periods whose eventual total fell inside the %d%% and %d%% ", pc[1], pc[2]),
                 "prediction intervals, by horizon",
                 if (!is.null(yl)) ", for all seasons pooled (thick solid line) and each season (see legend)," else ",",
                 " against the targets (dashed).",
                 if (n_missing) " Horizons with no estimable prediction interval are not shown.")
  list(plot = p, title = title, caption = paste(body, .eval_scope(val)), body = body)
}

# ---- WIS figure, the WIS decomposition by horizon (stacked bars, lower is better).
plot_wis_validation <- function(val) {   # scoringutils exports plot_wis
  w <- as.data.table(val$wis)[order(horizon)]
  long <- data.table::melt(
    w, id.vars = "horizon",
    measure.vars = c("dispersion", "overprediction", "underprediction"),
    variable.name = "component", value.name = "score")
  long[, component := factor(component,
        levels = c("underprediction", "overprediction", "dispersion"),
        labels = c("Under-prediction", "Over-prediction", "Dispersion"))]
  # Over- and under-prediction, opposite errors, are red and blue, and dispersion is
  # gray. The legend lists them in stacking order, top to bottom.
  cols <- c(`Under-prediction` = "#2a78d6", `Over-prediction` = "#e34948", Dispersion = "#898781")
  p <- ggplot(long, aes(factor(horizon), score, fill = component)) +
    geom_col(width = 0.65, colour = "white", linewidth = 0.4) +
    # Mean WIS above each bar. A horizon with WIS near zero otherwise looks empty.
    geom_text(data = w, aes(factor(horizon), wis, label = sprintf("%.2f", wis)),
              inherit.aes = FALSE, vjust = -0.5, size = .label_size()) +
    scale_fill_manual(values = cols, name = NULL, breaks = names(cols)) +
    scale_x_discrete(labels = .horizon_axis) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
    labs(x = "Horizon (days before the as-of date)",
         y = "Mean WIS") +
    .theme_cyc() +
    theme(panel.grid.minor = element_blank(), legend.direction = "vertical",
          legend.justification = c(1, 1), legend.background = element_blank(),
          legend.position = "inside", legend.position.inside = c(0.98, 0.98))
  title <- "Weighted interval score (WIS) decomposition by horizon"
  body  <- paste("Mean WIS (lower is better, given above each bar), split into prediction interval",
                 "width (dispersion), over-prediction, and under-prediction.")
  list(plot = p, title = title, caption = paste(body, .eval_scope(val)), body = body)
}

# ---- Coverage (A) above the WIS decomposition (B), as one figure.
plot_coverage_wis <- function(val) {
  a <- plot_validation(val); b <- plot_wis_validation(val)
  p <- a$plot / b$plot + patchwork::plot_annotation(tag_levels = "A")
  title <- "Prediction interval coverage (A) and weighted interval score (WIS) decomposition (B) by horizon"
  caption <- paste("(A)", a$body, "(B)", b$body, .eval_scope(val))
  list(plot = p, title = title, caption = caption)
}

# ---- Run-day figure, with completeness at run time, WIS, bias, and MAE by run day (in
# season, same-week horizon). Look for a smooth pattern across days. Each day's sample
# is small and overlaps the others, which makes the single best day partly luck.
plot_weekday_diagnostics <- function(val, cfg = CFG) {   # cfg names the disease and jurisdiction
  bw <- as.data.table(val$by_weekday_error)
  if (!nrow(bw)) { message("No same-week nowcasts to show by run day."); return(invisible(NULL)) }
  labs4 <- c(completeness_pct = "Reported at run time (% of eventual total)",
             wis              = "Mean WIS (lower is better)",
             bias_pct         = "Relative bias (%)",
             mae              = "MAE (cases)")
  long <- data.table::melt(bw, id.vars = "weekday",
                           measure.vars = names(labs4),
                           variable.name = "metric", value.name = "value")
  long[, metric := factor(labs4[as.character(metric)], levels = unname(labs4))]
  p <- ggplot(long, aes(weekday, value)) +
    geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
    geom_col(fill = .BLUE, width = 0.68) +
    facet_wrap(~ metric, scales = "free_y") +
    labs(x = "Run day (reports included through the previous day)", y = NULL) +
    .theme_cyc() +
    theme(panel.grid.minor = element_blank())
  n_runs <- if (length(unique(bw$n)) == 1L) as.character(bw$n[1]) else
              sprintf("%d to %d", min(bw$n), max(bw$n))
  title <- paste0("Nowcast quality by run day for ", cfg$disease, " cases among ", cfg$jurisdiction,
                  " residents")
  caption <- paste0("Same-week horizon, by run day. A run uses reports through the day before.",
                    if (bw$scope[1] == "all") " All weeks, in and out of season." else "",
                    " Each bar averages the ", n_runs, " runs made on that weekday across the ",
                    "scored seasons. Nowcasts made on consecutive days cover overlapping 7-day ",
                    "periods, so the bars are not independent. Read the pattern across days, not ",
                    "any single day. Relative bias is the geometric mean of the median nowcast ",
                    "divided by the eventual total (each at least 1 case), minus 1. Above 0% means ",
                    "the nowcast was too high. ", .eval_scope(val),
                    " WIS, weighted interval score. MAE, mean absolute error.")
  list(plot = p, title = title, caption = caption)
}

# ---- Summarise baselinenowcast's messages during a rebuild -------------------
# Collects the package's many messages into one summary table, grouping messages that
# differ only in their numbers. get_cyc_fit() wraps its call in this. Keep it out of
# the fingerprinted functions, or editing it would invalidate the cache.
.msg_key <- function(txt) {
  # Strip ANSI color codes first, since they contain digits.
  k <- gsub("\033\\[[0-9;]*[A-Za-z]", "", txt)
  k <- gsub("[0-9]+\\.[0-9]+|[0-9]+", "{n}", k)
  trimws(gsub("\\s+", " ", k))
}
.tally_messages <- function(expr) {
  seen <- new.env(parent = emptyenv())
  bump <- function(txt) {
    txt <-trimws(gsub("\033\\[[0-9;]*[A-Za-z]", "", txt))
    if (!nzchar(txt)) return(invisible())
    k <- .msg_key(txt)
    e <- seen[[k]]
    nums <- suppressWarnings(as.numeric(regmatches(
      txt, gregexpr("[0-9]+\\.[0-9]+|[0-9]+", txt))[[1]]))
    nums <- nums[is.finite(nums)]
    if (is.null(e)) seen[[k]] <- list(n = 1L, eg = txt, nums = nums)
    else seen[[k]] <- list(n = e$n + 1L,
                           eg = if (length(e$eg) < 3L && !(txt %in% e$eg))
                                  c(e$eg, txt) else e$eg,
                           nums = c(e$nums, nums))
  }
  val <- withCallingHandlers(
    expr,
    message = function(m) { bump(conditionMessage(m)); invokeRestart("muffleMessage") },
    warning = function(w) { bump(conditionMessage(w)); invokeRestart("muffleWarning") })
  ks <- ls(seen)
  tab <- if (!length(ks)) data.table() else rbindlist(lapply(ks, function(k) {
    e <- seen[[k]]
    data.table(n = e$n, message = k,
               num_min = if (length(e$nums)) min(e$nums) else NA_real_,
               num_max = if (length(e$nums)) max(e$nums) else NA_real_)
  }))
  if (nrow(tab)) setorder(tab, -n)
  list(value = val, tally = tab, examples = mget(ks, envir = seen))
}
.print_msg_tally <- function(tab) {
  if (!nrow(tab)) { message("No messages from baselinenowcast during the rebuild."); return(invisible()) }
  message("\n--- baselinenowcast said this during the rebuild ---")
  message("(numbers folded to {n}; num_min/num_max span the values seen)")
  print(tab[, .(n, num_min = round(num_min, 3), num_max = round(num_max, 3),
                message = substr(message, 1, 96))])
}

# The functions that build the cached history. Changing any of them forces a rebuild,
# as a settings change does. Their code is hashed without comments, and only code
# changes count.
.HISTORY_FNS <- c(".cyc_extract_horizons", ".cyc_asof_draws", ".with_seed", ".bnc_daily_draws",
                  ".cyc_horizon_history", ".cyc_eventual", ".cyc_horizons",
                  ".cyc_full_triangle", ".cyc_snapshot", ".cyc_reported",
                  ".trim_to_recent", ".hist_rows", ".n_retro_expected",
                  ".retro_counts")

# The baselinenowcast version is part of the cache key, since versions can differ in
# output.
.bnc_version <- function() as.character(utils::packageVersion("baselinenowcast"))
# Fingerprint of the history-building functions as written in the two files. It
# catches a session whose loaded code is out of date.
.source_fingerprint <- function(path = c("nowcast.R", "evaluation.R")) {
  if (!all(file.exists(path))) return(NA_character_)
  tryCatch({
    e <- new.env(parent = globalenv())
    for (p in path) {
      s   <- readLines(p, warn = FALSE)
      # Assembled from pieces to keep this line from matching itself as the RUN marker.
      cut <- grep(paste0("RUN", "  --"), s)[1]
      if (is.na(cut)) return(NA_character_)
      suppressWarnings(suppressMessages(
        eval(parse(text = paste(s[1:(cut - 2L)], collapse = "\n")), envir = e)))
    }
    .history_fingerprint(get(".HISTORY_FNS", envir = e), env = e)
  }, error = function(err) NA_character_)
}

.warn_if_stale_session <- function(path = c("nowcast.R", "evaluation.R")) {
  fp_file <- .source_fingerprint(path)
  if (is.na(fp_file)) return(invisible(FALSE))
  if (identical(fp_file, .history_fingerprint())) return(invisible(FALSE))
  warning(immediate. = TRUE, call. = FALSE,
    "Stale session: the history-building functions loaded in this session do not ",
    "match ", paste(path, collapse = " and "), ". You are about to rebuild with code ",
    "that is not what the files say. Restart R and run the files again. Re-running ",
    "them in this session will not remove functions that were deleted from them.")
  invisible(TRUE)
}

# A summary of the input data that changes if any record is added, removed, or
# changed. It holds the row count, total count, date ranges, and count-weighted date sums.
.data_fingerprint <- function(dt) {
  d <- as.data.table(dt)
  paste(nrow(d), sum(as.numeric(d$count)),
        min(d$reference_date), max(d$reference_date), min(d$report_date), max(d$report_date),
        sum(as.numeric(d$count) * as.integer(d$reference_date)),
        sum(as.numeric(d$count) * as.integer(d$report_date)), sep = "|")
}

# Builds the past nowcasts or loads them from the cache file, for validate_cyc() to
# score. rebuild = TRUE rebuilds even when the cache is current.
get_cyc_fit <- function(dt, cfg, rebuild = FALSE, cache_file = "past_nowcasts.rds",
                        draws_fn = .bnc_daily_draws) {
  # A change to the data, any setting that shapes the history, the code that builds it,
  # or the package version rebuilds the cache. The fit is saved with this same key.
  key <- list(data_fingerprint = .data_fingerprint(dt), code_fingerprint = .history_fingerprint(),
              bnc_version = .bnc_version(), max_delay = as.integer(cfg$max_delay),
              scale_factor = cfg$scale_factor, prop_delay = cfg$prop_delay,
              seed = if (is.null(cfg$seed)) NULL else as.integer(cfg$seed),
              draws = as.integer(cfg$draws), pi_levels = .pi_levels(cfg),
              eventual_days_final = as.integer(cfg$eventual_days_final))
  if (!rebuild && file.exists(cache_file)) {
    cached  <- readRDS(cache_file)
    changed <- names(key)[!vapply(names(key), function(k)
                 isTRUE(all.equal(cached[[k]], key[[k]], check.attributes = FALSE)), logical(1))]
    if (!length(changed)) {
      message("Using cached past nowcasts (", cache_file, ").")
      return(cached)
    }
    show <- function(x) if (is.null(x)) "none" else paste(x, collapse = "/")
    why  <- vapply(changed, function(k) switch(k,
              data_fingerprint = "the input data changed",
              code_fingerprint = paste0("the history-building code changed (",
                                        paste(.HISTORY_FNS, collapse = ", "), ")"),
              sprintf("%s %s -> %s", k, show(cached[[k]]), show(key[[k]]))), character(1))
    message("The cached history is out of date (", paste(why, collapse = "; "),
            "), so a full rebuild is required.")
  }
  .warn_if_stale_session()
  message("Rebuilding the past nowcasts (the slow step)...")
  .mt   <- .tally_messages(.cyc_horizon_history(dt, cfg, draws_fn))
  hist  <- .mt$value$history
  asof_status <- .mt$value$asof_status
  .print_msg_tally(.mt$tally)
  n_fail <- asof_status[in_season & !(nowcast_made), .N]
  n_part <- asof_status[in_season & nowcast_made & n_retro_used < n_retro_expected, .N]
  message(sprintf(paste("In-season as-of dates: %d with no nowcast, %d with prediction",
                        "intervals from fewer retrospective nowcasts than allocated",
                        "(see nowcast_status_table())."), n_fail, n_part))
  # Both eventual totals. Weeks old enough for the provisional total (max_delay days) are
  # kept, and `eventual` (the final total) stays NA until the week is eventual_days_final
  # days old.
  tr_rt <- setnames(.cyc_eventual(dt, cfg, cfg$max_delay), "eventual", "eventual_provisional")
  hist  <- merge(hist, tr_rt, by = "week_ending")
  hist  <- merge(hist, .cyc_eventual(dt, cfg, cfg$eventual_days_final), by = "week_ending", all.x = TRUE)
  hist  <- .add_season(hist, cfg)                 # mark in-season rows
  fit   <- c(list(history = hist, asof_status = asof_status, horizons = .cyc_horizons(cfg),
                  season_months = cfg$season_months),
             key)
  saveRDS(fit, cache_file)
  fit
}

# ===========================================================================
# SEASON REVIEW (after the season). One season against the others, week by week, for
# cases, reporting delay, and nowcast accuracy and bias, by week of the year.
#
# Weekly reporting measures from the case data at the `days` standard. Counts cases
# reported within `days` of diagnosis, in weeks at least `days` old. Weeks are MMWR
# weeks (Sunday to Saturday), in season by their Wednesday, with year the season and week
# the week within it (.season_week()). Mean delay is averaged over cases. pct_late is the
# share reported after cfg$max_delay days.
.weekly_reporting <- function(dt, cfg, days) {
  x <- dt[report_date >= reference_date][, delay := as.integer(report_date - reference_date)]
  x <- x[delay <= days]
  x[, sat := reference_date + (6L - as.integer(format(reference_date, "%w")))]
  x <- x[sat + days <= max(dt$report_date) & .in_season(sat, cfg)]
  x[, .(cases = as.numeric(sum(count)), mean_delay = sum(delay * count) / sum(count),
        pct_7 = 100 * sum(count[delay <= 7]) / sum(count),
        pct_late = 100 * sum(count[delay > cfg$max_delay]) / sum(count)),
    by = .(year = .season_of(sat, cfg), week = .season_week(sat, cfg))]
}

# `val` is validate_cyc() over every season to show, with standard = "final", which puts
# cases, delays, and scores on one standard. Log-scale WIS and relative bias are
# averaged over the daily nowcasts whose 7-day window ends in each week, separately for
# each horizon.
plot_season_review <- function(dt, val, cfg, focus_year = cfg$holdout_year,
                               horizons = c(0L, 7L)) {
  days <- val$standard$days
  if (is.null(days) || !identical(val$standard$type, "final"))
    stop("val must be scored with standard = \"final\" (", cfg$eventual_days_final,
         " days), so cases, delays and scores share one standard.")
  wr  <- .weekly_reporting(as.data.table(dt), cfg, days)
  sc  <- as.data.table(val$scores)[horizon %in% horizons]
  sc[, sat := week_ending + (6L - as.integer(format(week_ending, "%w")))]
  # Only weeks with all 7 daily windows scored. Weeks at the edges would average fewer
  # days.
  ws  <- sc[, .(wis_log = mean(wis_log), bias = .rel_bias(nowcast, eventual), n_days = .N),
            by = .(year = .season_of(sat, cfg), week = .season_week(sat, cfg), horizon)]
  ws  <- ws[n_days == 7L][, n_days := NULL]
  hz <- function(h) sub("^S", "s", .horizon_label(h))
  m_lab <- c(cases = sprintf("Weekly cases (within %d days)", days),
             mean_delay = "Mean reporting delay (days)",
             pct_7 = "% reported within 7 days",
             pct_late = sprintf("%% reported on days %d to %d", cfg$max_delay + 1L, days),
             setNames(paste0("Log WIS, ", hz(horizons)), paste0("wis_", horizons)),
             setNames(paste0("Bias (%), ", hz(horizons)), paste0("bias_", horizons)))
  # Panel letters in reading order, left to right and then top to bottom.
  m_lab <- setNames(paste0(LETTERS[seq_along(m_lab)], ". ", m_lab), names(m_lab))
  long <- rbind(
    melt(wr, id.vars = c("year", "week"), variable.name = "measure", value.name = "value"),
    ws[, .(year, week, measure = paste0("wis_", horizon), value = wis_log)],
    ws[, .(year, week, measure = paste0("bias_", horizon), value = bias)])
  long <- long[year %in% unique(c(cfg$train_years, focus_year))]
  long[, measure := factor(m_lab[as.character(measure)], levels = m_lab)]

  long[, year := factor(year)]
  foc <- long[year == focus_year]; oth <- long[year != focus_year]
  # Earlier seasons in their fixed colors and the focus season in blue, in one legend
  # ordered as in the nowcast figure, with the focus season first and then earlier seasons,
  # newest first.
  prev  <- setdiff(levels(long$year), as.character(focus_year))
  yrs   <- c(as.character(focus_year), rev(prev))
  pal   <- c(.year_colors(prev), setNames(.BLUE, as.character(focus_year)))
  lty   <- c(.year_linetypes(prev), setNames("solid", as.character(focus_year)))
  lw    <- ifelse(names(pal) == as.character(focus_year), 1.1, 0.6)
  # The % reported within 7 days panel runs from 0 to 100, and both WIS panels from 0 to
  # 0.5, which lets the horizons compare directly. The bias panels always include 0,
  # drawn as a reference line.
  b_lab <- m_lab[paste0("bias_", horizons)]
  span <- rbind(
    data.table(measure = m_lab[["pct_7"]], value = c(0, 100)),
    data.table(measure = rep(m_lab[paste0("wis_", horizons)], each = 2), value = c(0, 0.5)),
    data.table(measure = b_lab, value = 0))
  span[, `:=`(measure = factor(measure, levels = m_lab), week = min(long$week))]
  zero <- data.table(measure = factor(b_lab, levels = m_lab), y = 0)
  # Whole-number ticks except on the small-valued WIS panels.
  brk <- function(lim) { b <- pretty(lim); if (diff(lim) < 3) return(b)
                         b <- b[b == round(b)]; if (length(b) >= 2) b else seq(ceiling(lim[1]), floor(lim[2])) }
  # Seasons are named "2023–2025" when within a year, otherwise "2022–23 to 2024–25".
  foc_lab  <- .season_label(focus_year, cfg)
  pr       <- range(as.integer(prev))
  prev_lab <- if (identical(.season_label(pr[1], cfg), as.character(pr[1]))) paste(pr, collapse = "–")
              else paste(.season_label(pr, cfg), collapse = " to ")
  title <- sprintf(paste0("Weekly %s cases, reporting delay, and nowcast accuracy and bias among %s ",
                          "residents, %s compared with %s"), cfg$disease, cfg$jurisdiction, foc_lab, prev_lab)
  ha <- .horizon_adj(horizons)
  caption <- paste(
    sprintf("Each point is one week (Sunday to Saturday), for %s (thick solid line) and earlier seasons (see legend).", foc_lab),
    sprintf(paste("Panels A to D describe the cases reported within %d days of diagnosis. Panels E to H",
                  "score the nowcast, with the %s horizon on the left and the %s horizon on the right."),
            days, ha[1], ha[2]),
    "Log WIS is the weighted interval score computed on log(count + 1), which measures relative error",
    "(Bosse et al. 2023). Lower is better. Bias is the relative bias, the geometric mean of the median",
    "nowcast divided by the final eventual total (each at least 1 case), minus 1. Below 0% means the",
    "nowcast was too low. Each point in panels E to H averages the week's 7 daily nowcasts. Weeks with",
    "fewer than 7 scored nowcasts are not shown.",
    .eval_scope(val))

  p <- ggplot(foc, aes(week, value, colour = year, linetype = year)) +
    geom_blank(data = span, inherit.aes = FALSE, aes(week, value)) +
    geom_hline(data = zero, aes(yintercept = y), colour = "grey45", linewidth = 0.4) +
    geom_line(data = oth, aes(group = year), linewidth = 0.6) +
    geom_line(linewidth = 1.1) +
    geom_point(size = 1.5) +
    facet_wrap(~ measure, ncol = 2, scales = "free_y") +
    scale_colour_manual(values = pal, breaks = yrs, labels = .season_label(yrs, cfg), name = NULL,
                        guide = guide_legend(override.aes = list(linewidth = lw[match(yrs, names(pal))]))) +
    scale_linetype_manual(values = lty, breaks = yrs, labels = .season_label(yrs, cfg), name = NULL) +
    scale_y_continuous(breaks = brk) +
    scale_x_continuous(breaks = seq(2 * floor(min(long$week) / 2), max(long$week), by = 2),
                       minor_breaks = seq(min(long$week), max(long$week), by = 1),
                       labels = .week_label, expand = expansion(mult = c(0.02, 0.02))) +
    labs(x = "Week of the year of diagnosis", y = NULL) +
    .theme_cyc() +
    # One-row legend above the panels at the right, and bold panel titles on white.
    theme(legend.position = "top", legend.justification = "right",
          legend.direction = "horizontal", legend.margin = margin(0, 0, 0, 0),
          legend.background = element_blank(), legend.key = element_blank(),
          legend.key.width = unit(1.1, "cm"),   # long enough to show each line type
          plot.margin = margin(5.5, 12, 5.5, 5.5),   # room for the legend's last label
          strip.background = element_blank(),
          strip.text = element_text(face = "bold", hjust = 0),
          panel.grid.minor = element_blank())
  list(plot = p, title = title, caption = caption,
       data = dcast(long, year + week ~ measure, value.var = "value"))
}

# Post-season flipbook of the nowcast as of one day each week across a whole season,
# against the final eventual totals (cfg$eventual_days_final), which were known only
# after the season. Each frame uses only the reports received by its as-of date. Frames
# fall on `weekday` (0 = Sunday), by default the weekday of cfg$asof. The x-axis spans
# the season and the weeks before it that the first frame nowcasts, which lets every
# frame show its full nowcast. The static grid shows `n_grid` evenly spaced frames, and
# the GIF shows them all. Writes files only when asked.
make_postseason_flipbook <- function(dt, cfg, year = cfg$holdout_year, n_grid = 6L,
                                     weekday = if (is.null(cfg$asof)) 2L else as.integer(format(as.Date(cfg$asof), "%w")),
                                     draws_fn = .bnc_daily_draws, gif_file = NULL, grid_file = NULL,
                                     save_gif = FALSE, save_grid = FALSE, fps = 1.4) {
  dt   <- as.data.table(dt)
  days <- as.integer(cfg$eventual_days_final)
  first <- .season_dates(year, cfg)[1]; last <- .season_dates(year, cfg)[2]
  # Frames fall on every `weekday` whose 7-day period lies inside the season and whose
  # final eventual total is already known.
  ends <- seq(first + 6L, last, by = "day")
  ends <- ends[as.integer(format(ends, "%w")) == weekday]
  ev_all <- .cyc_eventual(dt, cfg, days)
  ends <- ends[ends %in% ev_all$week_ending]
  if (length(ends) < 2L) {
    message("No post-season flipbook for ", .season_label(year, cfg), ": fewer than two weeks have a final ",
            "eventual total (reports through ", .us_date(max(dt$report_date)), ").")
    return(invisible(NULL))
  }
  # Each frame nowcasts length(horizons) weeks, and the axis starts that many weeks, less
  # one, before the first frame.
  lead <- length(.cyc_horizons(cfg)) - 1L
  xlim <- c(min(ends) - 7L * lead, max(ends))
  eventual <- ev_all[week_ending %in% seq(xlim[1], xlim[2], by = 7L)]
  frames <- lapply(ends, function(a)
    as.data.table(cyc_weekly_bins(dt, cfg, asof = a, n_bins = as.integer(a - xlim[1]) %/% 7L + 1L,
                                   draws_fn = draws_fn))[week_ending >= xlim[1]])
  ymax <- max(eventual$eventual, unlist(lapply(frames, function(b) b[type == "nowcast", hi_out])), na.rm = TRUE)
  ylim <- c(0, ymax * 1.05)
  nc_lab <- .fb_nc_lab(cfg)
  plots <- Map(function(a, b) .cyc_flipbook_frame_plot(a, b, eventual, xlim, ylim, nc_lab), ends, frames)

  pick <- unique(round(seq(1L, length(ends), length.out = min(n_grid, length(ends)))))
  grid <- .cyc_flipbook_grid_plot(ends[pick], frames[pick], eventual, xlim, ylim, nc_lab)

  if (isTRUE(save_gif)  && is.null(gif_file))  gif_file  <- sprintf("flipbook_postseason_%d.gif", year)
  if (isTRUE(save_grid) && is.null(grid_file)) grid_file <- sprintf("flipbook_postseason_grid_%d.png", year)
  # Supplementary figures have no pixel limit.
  .write_flipbook(plots, grid, gif_file, grid_file, fps, cfg, Inf, what = "post-season flipbook")
  title <- sprintf(paste0("Weekly nowcasts of %s cases among %s residents across the %s season ",
                          "compared with the final eventual totals"), cfg$disease, cfg$jurisdiction,
                   .season_label(year, cfg))
  caption <- paste(sprintf(paste0("Each panel shows the nowcast as of one date (the panel label). The ",
                                  "final eventual total was known only after the season. The panels are ",
                                  "%d of the %d weekly nowcasts, evenly spaced from %s to %s. The first %d ",
                                  "weeks shown precede the season, so the earliest panels show their full ",
                                  "nowcast."),
                           length(pick), length(ends), .us_date(min(ends)), .us_date(max(ends)), lead),
                   .fb_key_sentence(cfg, days))
  invisible(list(plot = grid, title = title, caption = caption, plots = plots, asof_dates = ends,
                 eventual = eventual, xlim = xlim, ylim = ylim))
}

# ===========================================================================
# SUMMARY NUMBERS (from the evaluation). Each number the manuscript takes from the data,
# one row per number, labeled with its topic and statement. asof is the date for the
# current nowcast (one model call).
summary_numbers <- function(fit, dt, cfg, asof = NULL) {
  dt <- as.data.table(dt); h <- fit$history
  c80 <- sprintf("cover%d_pct", .pi_pct(.pi_levels(cfg))[2])
  out <- list()
  add <- function(topic, statement, value)
    out[[length(out) + 1L]] <<- data.table(topic = topic, statement = statement,
                                           value = as.character(value))
  pct <- function(x) sprintf("%.1f%%", x)
  val <- function(...) suppressWarnings(suppressMessages(validate_cyc(h, cfg, season_only = TRUE, ...)))

  if (!is.null(asof)) {
    b <- suppressMessages(cyc_weekly_bins(dt, cfg, as.Date(asof)))
    if (!is.null(attr(b, "no_nowcast"))) {
      add("current nowcast", "no nowcast as of the as-of date", attr(b, "no_nowcast"))
    } else {
      ld <- b[week_ending == max(week_ending)]
      add("current nowcast", "7-day period ending (as-of date)", .us_date(ld$week_ending))
      add("current nowcast", "cases reported so far", ld$observed)
      if (isFALSE(ld$nowcast_ok)) {
        add("current nowcast", "nowcast", sprintf("withheld: fewer than %d cases reported", cfg$min_obs_nowcast))
      } else {
        add("current nowcast", "nowcast (median)", round(ld$nowcast))
        add("current nowcast", "50% prediction interval", sprintf("%d-%d", round(ld$lo_in), round(ld$hi_in)))
        add("current nowcast", "80% prediction interval", sprintf("%d-%d", round(ld$lo_out), round(ld$hi_out)))
      }
      r <- attr(b, "retro")
      if (!is.null(r) && !anyNA(r))
        add("current nowcast", "retrospective nowcasts behind the prediction intervals",
            sprintf("%d of %d", r[["used"]], r[["expected"]]))
    }
  }

  # In-season as-of dates where the model made no nowcast, or estimated the prediction
  # intervals from fewer retrospective nowcasts than allocated, by season.
  if (!is.null(fit$asof_status)) {
    ns <- nowcast_status_table(fit, cfg)[, .(no = sum(no_nowcast), fewer = sum(fewer_retro),
                                             n = sum(asof_dates)), by = season]
    for (i in seq_len(nrow(ns))) {
      add("model failures", sprintf("in-season as-of dates with no nowcast, %d", ns$season[i]),
          sprintf("%d of %d", ns$no[i], ns$n[i]))
      add("model failures", sprintf("in-season as-of dates with fewer retrospective nowcasts than allocated, %d",
                                    ns$season[i]), sprintf("%d of %d", ns$fewer[i], ns$n[i]))
    }
  }

  # The training seasons, at the provisional standard.
  vt <- val(years = cfg$train_years)
  bh <- as.data.table(vt$by_horizon)
  add("training seasons", "pooled 80% coverage, same week", pct(bh[horizon == 0][[c80]]))
  add("training seasons", "pooled 80% coverage, 1 week prior", pct(bh[horizon == 7][[c80]]))
  yh <- as.data.table(vt$by_year_horizon)[horizon == 7]
  for (i in seq_len(nrow(yh)))
    add("training seasons", sprintf("80%% coverage, 1 week prior, %d", yh$epiyear[i]), pct(yh[[c80]][i]))
  w <- as.data.table(vt$wis)
  add("training seasons", "prediction interval width share of WIS, same week", pct(100 * w[horizon == 0, dispersion / wis]))
  add("training seasons", "under-prediction share of WIS, 1 week prior", pct(100 * w[horizon == 7, underprediction / wis]))
  we <- as.data.table(vt$by_weekday_error)
  wkend <- as.character(we$weekday) %in% c("Sat", "Sun")
  add("run day", "mean WIS, weekend vs. weekday runs", sprintf("%.2f vs. %.2f", mean(we$wis[wkend]), mean(we$wis[!wkend])))
  add("run day", "mean bias, weekend vs. weekday runs",
      sprintf("%+.1f%% vs. %+.1f%%", mean(we$bias_pct[wkend]), mean(we$bias_pct[!wkend])))
  # For the bands just below and at the minimum count, the nowcast's error against the
  # reported count's. The minimum count is chosen on the training seasons and tested on
  # the holdout.
  floor_rows <- function(v, which_seasons) {
    mo <- .cyc_min_count(cfg)
    if (mo <= 0L) return(invisible())
    rb <- as.data.table(v$by_reported_band)
    lo <- as.integer(sub("[-+].*", "", as.character(rb$band)))      # each band's lower edge
    edges <- .band_edges(mo)
    below <- max(edges[edges < mo])
    for (e in c(below, mo)) {
      if (is.na(e)) next
      i   <- which(lo == e)
      nxt <- edges[edges > e][1]
      lab <- if (length(i)) as.character(rb$band[i]) else if (is.na(nxt)) sprintf("%d+", e)
             else if (nxt - 1L == e) as.character(e) else sprintf("%d-%d", e, nxt - 1L)
      add("minimum count", sprintf("%s, same week, %s cases reported: mean absolute error, nowcast vs. reported count",
                                      which_seasons, lab),
          if (length(i)) sprintf("%.1f vs. %.1f (n = %d)", rb$mae_nowcast[i], rb$mae_reported[i], rb$n[i])
          else "no nowcasts in this band")
    }
  }
  floor_rows(vt, sprintf("%s, %d-day standard", paste(range(cfg$train_years), collapse = "-"),
                         cfg$max_delay))
  add("method", "delay window, adopted setting (diagnosis dates)",
      .delay_window(cfg$scale_factor, cfg$prop_delay, cfg$max_delay))

  # The holdout season, at both standards.
  hy <- cfg$holdout_year
  vr <- val(years = hy)
  vf <- val(years = hy, standard = "final")
  floor_rows(vr, sprintf("%d, %d-day standard", hy, cfg$max_delay))
  floor_rows(vf, sprintf("%d, %d-day standard", hy, cfg$eventual_days_final))
  for (hz in c(0L, 7L))
    add("holdout season", sprintf("%d 80%% coverage, %s, %d-day standard", hy,
                      if (hz == 0L) "same week" else "1 week prior", cfg$max_delay),
        pct(as.data.table(vr$by_horizon)[horizon == hz][[c80]]))
  m7 <- as.data.table(vr$scores)[horizon == 7L]
  add("holdout season", sprintf("1 week prior, %d-day standard: nowcasts scored", cfg$max_delay),
      nrow(m7))
  add("holdout season", sprintf("1 week prior, %d-day standard: misses above / below the 80%% prediction interval", cfg$max_delay),
      sprintf("%d / %d", sum(m7$eventual > m7$hi_out), sum(m7$eventual < m7$lo_out)))
  for (hz in c(0L, 7L, 14L, 21L))
    add("holdout season", sprintf("%d 80%% coverage, horizon %d days, %d-day standard", hy, hz, cfg$eventual_days_final),
        pct(as.data.table(vf$by_horizon)[horizon == hz][[c80]]))
  # Late reports, on the nowcasts scored by both standards.
  both <- merge(as.data.table(vf$scores),
                as.data.table(vr$scores)[, .(asof, horizon, eventual_prov = eventual)], by = c("asof", "horizon"))
  lt <- both[, .(late = mean(eventual - eventual_prov),
                 shortfall = mean(eventual - observed) - mean(pmax(nowcast - observed, 0))),
             by = horizon][order(horizon)]
  # The late reports per 7-day total are the same at every horizon, and one row reports
  # them (as a range if they ever differ).
  lr <- range(lt$late)
  add("holdout season", sprintf("cases per 7-day total reported days %d-%d", cfg$max_delay + 1L,
                    cfg$eventual_days_final),
      if (diff(lr) < 0.005) sprintf("%.2f", lr[1]) else sprintf("%.2f to %.2f", lr[1], lr[2]))
  for (i in which(lt$horizon > 0L & lt$shortfall > 0))
    add("holdout season", sprintf("late reports' share of the shortfall, horizon %d", lt$horizon[i]),
        pct(100 * lt$late[i] / lt$shortfall[i]))
  # Share of in-season cases reported after the provisional standard (of those reported
  # within the final one), by season.
  wr <- .weekly_reporting(dt, cfg, cfg$eventual_days_final)[year %in% c(cfg$train_years, hy)]
  ls <- wr[, .(late = sum(pct_late * cases) / sum(cases)),
           by = .(grp = ifelse(year == hy, as.character(hy), paste(range(cfg$train_years), collapse = "-")))]
  for (i in seq_len(nrow(ls)))
    add("holdout season", sprintf("%% of cases reported days %d-%d, %s", cfg$max_delay + 1L,
                      cfg$eventual_days_final, ls$grp[i]), pct(ls$late[i]))
  rbindlist(out)
}

# ===========================================================================
# RUN  -- run everything above once. Before the season, score the training seasons.
# After it, score the holdout season too.
# ===========================================================================
if (!exists("dt_cyc"))
  stop("No case data loaded: run nowcast.R first (at least through Step 1).")

## ---- Step 1: past nowcasts (cached) --------------------------------------------
# Loads past_nowcasts.rds, or rebuilds it (which can take an hour or more) when the data,
# settings, code, or baselinenowcast version changed. rebuild = TRUE forces a rebuild.
fit_cyc <- get_cyc_fit(dt_cyc, CFG, rebuild = FALSE)
## Where the model could not nowcast. By season and month, in season: as-of dates with no
## nowcast, and those whose prediction intervals rest on fewer retrospective nowcasts
## than allocated (the package drops any it cannot fit, which happens when few cases are
## reported on their own diagnosis date). These are saved with the past nowcasts, in
## fit_cyc$asof_status. A failed as-of date has no nowcasts, so its weeks go unscored at
## that horizon.
print(nowcast_status_table(fit_cyc, CFG))
print(nowcast_status_detail(fit_cyc, CFG), nrows = 500)   # each affected date, with the reason
fig_status <- plot_nowcast_status(fit_cyc, CFG); fig_status$plot; print_caption(fig_status)
# fwrite(fit_cyc$asof_status, "nowcast_status_by_asof.csv")   # every as-of date, to share
# save_cyc_fig("nowcast_status.png", fig_status$plot, width = 6.5, height = 7, max_px = Inf)

## ---- Step 2: the training seasons -------------------------------------------
# The seasons the parameters were chosen on (in sample), at the provisional standard.
val_tr <- validate_cyc(fit_cyc$history, CFG, years = CFG$train_years, season_only = TRUE)
print(val_tr$eval_period)         # diagnosis-date span of what was scored
## The main results, coverage and completeness by horizon. The columns are
##   n, the nowcasts scored
##   cover50_pct and cover80_pct, the % of eventual totals inside the 50% and 80%
##     prediction intervals
##   completeness_pct, the % of the eventual total reported by the as-of date
##   inc_actual and inc_pred, the cases still to come, actual and nowcast
##   n_withheld, the same-week nowcasts the display withholds (fewer than
##     CFG$min_obs_nowcast cases reported)
print(val_tr$by_horizon)
print(val_tr$by_year_horizon)     # the coverage, by season
## Sets CFG$min_obs_nowcast. Same week, by cases reported by the as-of date. The minimum
## count is the smallest count at which the nowcast is closer to the eventual total than
## the reported count.
print(reported_band_table(val_tr))
# for_word(reported_band_table(val_tr))   # tab-separated, for pasting into Word
## Coverage and the WIS decomposition by horizon, and nowcast quality by run day.
fig_cov_wis <- plot_coverage_wis(val_tr);        fig_cov_wis$plot; print_caption(fig_cov_wis)
fig_runday  <- plot_weekday_diagnostics(val_tr); fig_runday$plot;  print_caption(fig_runday)
# save_cyc_fig("coverage_wis_by_horizon.png", fig_cov_wis$plot, width = 6.5, height = 6.5)
# Supplementary figures have no pixel limit.
# save_cyc_fig("run_day.png", fig_runday$plot, width = 6.5, height = 4.2, max_px = Inf)

## ---- Step 3: the holdout season, post-season ------------------------------------
# Every season scored at the final (eventual_days_final days) standard. Shows cases,
# reporting delay, log-scale WIS, and relative bias by week of the year, with the holdout
# season against the rest.
val_all <- validate_cyc(fit_cyc$history, CFG, years = c(CFG$train_years, CFG$holdout_year),
                        season_only = TRUE, standard = "final")
rev <- plot_season_review(dt_cyc, val_all, CFG); rev$plot; print_caption(rev)
## The minimum count, chosen on the training seasons (Step 2) and tested here on the
## holdout season alone, at both standards. Check each band's n, since the low bands may
## be small.
val_ho   <- validate_cyc(fit_cyc$history, CFG, years = CFG$holdout_year, season_only = TRUE)
val_ho30 <- validate_cyc(fit_cyc$history, CFG, years = CFG$holdout_year, season_only = TRUE,
                         standard = "final")
print(reported_band_table(val_ho))     # max_delay standard
print(reported_band_table(val_ho30))   # eventual_days_final standard
# save_cyc_fig("season_review.png", rev$plot, width = 6.5, height = 7)
# Post-season flipbook, with one nowcast per week of the season against the final eventual
# totals (one model call per frame).
fb_post <- make_postseason_flipbook(dt_cyc, CFG); fb_post$plot; print_caption(fb_post)
# for (p in fb_post$plots) print(p)    # page through every frame
# make_postseason_flipbook(dt_cyc, CFG, save_gif = TRUE, save_grid = TRUE)

## ---- Step 4: summary numbers -------------------------------------------------------
# Every number the manuscript quotes from this evaluation, labeled by topic. The current
# nowcast is as of CFG$asof (yesterday when NULL).
numbers <- summary_numbers(fit_cyc, dt_cyc, CFG, asof = cyc_asof(CFG))
print(numbers, nrows = 200)
