# =============================================================================
# Evaluation of the weekly cyclosporiasis nowcast. Rebuilds the nowcast for each past
# as-of date from the reports available then, saves these in a cache, and scores them
# against the eventual totals. Run it before the season on the training seasons and
# after the season on the holdout season. The routine nowcast in cyc_nowcast.R never
# uses it.
#
# Uses the settings, functions, and data loaded by cyc_nowcast.R. Run that file first.
#
# Requires: data.table, ggplot2, baselinenowcast, scoringutils.
# =============================================================================

suppressWarnings(suppressMessages(library(data.table)))
if (!exists("CFG") || !exists(".cyc_asof_draws"))
  stop("Run cyc_nowcast.R first: this script uses its settings and functions.")

# ---------------------------------------------------------------------------
# FUNCTIONS
# ---------------------------------------------------------------------------

# Past nowcasts. For each past as-of date, one model call gives every horizon as the
# display would have shown it then. Stores the weekday of the as-of date.
# validate_cyc() converts it to the run day.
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
  out <- lapply(asof_dates, function(a) {
    a  <- as.Date(a, origin = "1970-01-01")
    dd <- .cyc_asof_draws(dt, cfg, a, draws_fn, rt_full = rt_full)
    if (is.null(dd)) return(NULL)
    hh <- .cyc_extract_horizons(dd, dt, cfg, a)
    if (!nrow(hh)) return(NULL)
    hh[, `:=`(asof = a, asof_wday = as.integer(format(a, "%w")))]
    hh
  })
  rbindlist(out)
}

# Splits the season into equal calendar thirds (early, mid, late) by each window's
# Wednesday. Off-season windows get NA. The result is an ordered factor, so
# order(phase) sorts by time.
.season_phase <- function(week_ending, cfg) {
  sm  <- as.integer(cfg$season_months)
  wed <- .win_wed(as.Date(week_ending))
  yr  <- data.table::year(wed)
  start <- as.Date(sprintf("%04d-%02d-01", yr, sm[1]))
  em    <- sm[2] %% 12L + 1L                       # first month after the season
  ey    <- yr + as.integer(sm[2] == 12L)           # ...rolling into next year if it ends in Dec
  end   <- as.Date(sprintf("%04d-%02d-01", ey, em)) - 1L   # last day of the last season month
  frac  <- as.numeric(wed - start) / as.numeric(end - start)
  ph <- as.character(cut(frac, breaks = c(-Inf, 1/3, 2/3, Inf),
                         labels = c("early", "mid", "late")))
  ph[!.in_season(week_ending, cfg)] <- NA
  factor(ph, levels = c("early", "mid", "late"), ordered = TRUE)
}

# WIS (Bracher et al. 2021) and its parts from scoringutils, one row per value of y.
# Dispersion is the prediction interval width. Overprediction and underprediction
# measure how far the eventual total falls below or above the prediction intervals.
# Coverage is computed from the stored bounds instead, because scoringutils defaults
# to 50% and 90% and this project uses CFG$pi_levels (50% and 80%).
# log = TRUE scores log(x + 1), using scoringutils' log_shift. Quiet and busy weeks are
# then judged by relative error.
.wis_scoringutils <- function(y, q, log = FALSE) {
  if (!requireNamespace("scoringutils", quietly = TRUE))
    stop("validate_cyc() scores WIS with scoringutils; install.packages(\"scoringutils\").")
  q  <- as.data.table(q)
  qc <- grep("^q[0-9]{3}$", names(q), value = TRUE)
  # Long format. unlist() goes column by column, so row_id must vary fastest.
  long <- data.table(row_id         = rep(seq_along(y), times = length(qc)),
                     observed       = rep(as.numeric(y), times = length(qc)),
                     quantile_level = rep(as.numeric(substring(qc, 2)) / 1000, each = length(y)),
                     predicted      = as.numeric(unlist(q[, qc, with = FALSE], use.names = FALSE)))
  fc <- scoringutils::as_forecast_quantile(long, forecast_unit = "row_id",
          observed = "observed", predicted = "predicted", quantile_level = "quantile_level")
  if (isTRUE(log))
    fc <- scoringutils::transform_forecasts(fc, fun = scoringutils::log_shift, offset = 1)
  s  <- as.data.table(scoringutils::score(fc))
  if (isTRUE(log)) s <- s[scale == "log"]
  setorder(s, row_id)
  if (nrow(s) != length(y))
    stop("scoringutils returned ", nrow(s), " scores for ", length(y), " rows.")
  s[, .(dispersion, overprediction, underprediction, wis)]
}

# Scores the past nowcasts by horizon, run weekday, season, and season phase.
# `years` gives the seasons to score, e.g. CFG$train_years. Daily as-of dates overlap,
# which leaves coverage unbiased but makes it look more precise than it is.
# season_only = TRUE limits the tables to in-season periods.
# `standard` is "provisional" (cfg$eventual_days_provisional, the default) or "final"
# (cfg$eventual_days_final). Weeks not yet that old are not scored.
# report_bands gives the lower bounds of the bands of cases reported so far used in
# by_reported_band. The publishing floor is always added as a bound.
validate_cyc <- function(fit_history, cfg, years,
                         levels = .pi_levels(cfg),
                         season_months = cfg$season_months, season_only = FALSE,
                         standard = c("provisional", "final"),
                         report_bands = c(5L, 10L, 15L, 20L)) {
  standard <- match.arg(standard)
  lv <- .pi_levels(list(pi_levels = levels)); p <- .pi_pct(lv)
  d <- as.data.table(copy(fit_history))
  if (standard == "provisional") {
    if (!"eventual_provisional" %in% names(d))
      stop("fit_history has no eventual_provisional column; rebuild the cache with the current code.")
    d[, eventual := eventual_provisional]
  }
  d <- d[is.finite(nowcast) & is.finite(eventual) & nowcast > 0]
  d <- .add_season(d, list(season_months = season_months))   # mark in-season rows
  d[, epiyear := .mmwr_year(.win_wed(week_ending))]          # season of each week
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

  # Coverage columns are named for the configured levels (e.g. cover80_pct).
  nm_in <- sprintf("cover%d_pct", p[1]); nm_out <- sprintf("cover%d_pct", p[2])

  # ---- Run-day diagnostics at the same-week horizon, in season ---------------
  # Does the run day change how complete the week is and how good the nowcast is?
  # bias_pct is the geometric mean of nowcast / eventual total, minus 1 (positive means
  # the nowcast runs high). mae is in cases.
  we    <- test[horizon == 0]
  wscope <- if (any(we$in_season)) "in-season" else "all"
  if (wscope == "in-season") we <- we[in_season == TRUE]
  we <- we[eventual > 0 & nowcast > 0]              # log-ratio needs positives
  by_weekday_error <- we[, .(
      n                = .N,
      completeness_pct = round(100 * mean(observed / eventual), 1),
      wis              = round(mean(wis), 2),
      bias_pct         = round(100 * (exp(mean(log(nowcast / eventual))) - 1), 1),
      mae              = round(mean(abs(nowcast - eventual)), 2)),
    by = asof_wday][order(asof_wday)]
  # Labeled by run day (the day after the as-of date). The cache stores the as-of
  # weekday.
  by_weekday_error[, weekday := factor(.DOW7[(asof_wday + 1L) %% 7L + 1L], levels = .DOW7)]
  by_weekday_error[, scope := wscope]
  by_weekday_error <- by_weekday_error[,
    .(weekday, n, completeness_pct, wis, bias_pct, mae, scope)]

  # ---- Season phase (early / mid / late) at the same-week horizon ------------
  # An overall bias near zero can hide errors that cancel across the season.
  sp <- test[horizon == 0 & in_season == TRUE]
  by_season_phase <- data.table()
  if (nrow(sp) && !is.null(sm)) {
    sp <- copy(sp)[eventual > 0 & nowcast > 0]
    sp[, phase := .season_phase(week_ending, list(season_months = sm))]
    by_season_phase <- sp[!is.na(phase), .(
        n                = .N,
        completeness_pct = round(100 * mean(observed / eventual), 1),
        bias_pct         = round(100 * (exp(mean(log(nowcast / eventual))) - 1), 1),
        wis              = round(mean(wis), 2),
        mean_eventual    = round(mean(eventual), 1)),
      by = phase][order(phase)]
  }

  scored <- if (isTRUE(season_only)) test[in_season == TRUE] else test
  if (isTRUE(season_only) && !nrow(scored))
    stop("season_only = TRUE but no scored periods fall inside the season window (season_months).")

  # By horizon: completeness (observed / eventual total) and the cases still to come,
  # actual and predicted. If inc_pred is well below inc_actual, the delay estimate
  # overstates completeness. n_withheld counts periods the display would withhold,
  # which are still scored.
  .mo <- if (is.null(cfg$min_obs_nowcast)) 0L else as.integer(cfg$min_obs_nowcast)
  # The same count floor as the display.
  scored[, .withheld := observed < .mo & horizon == 0L]
  by_horizon <- scored[, .(n = .N,
                           ci = round(100 * mean(cover_in),  1),
                           co = round(100 * mean(cover_out), 1),
                           completeness_pct = round(100 * mean(observed / pmax(eventual, 1)), 1),
                           inc_actual = round(mean(eventual - observed), 2),
                           inc_pred   = round(mean(pmax(nowcast - observed, 0)), 2),
                           n_withheld = sum(.withheld)),
                       by = horizon][order(horizon)]
  setnames(by_horizon, c("ci", "co"), c(nm_in, nm_out))

  # The same coverage for each season. Pooling can hide a season that differs from the
  # rest.
  by_year_horizon <- scored[, .(n = .N,
                                ci = round(100 * mean(cover_in),  1),
                                co = round(100 * mean(cover_out), 1)),
                            by = .(epiyear, horizon)][order(epiyear, horizon)]
  setnames(by_year_horizon, c("ci", "co"), c(nm_in, nm_out))

  # The same accuracy measures for the periods the display publishes. n_withheld counts
  # the periods left out.
  pub <- scored[!(.withheld)]
  by_horizon_published <- if (!nrow(pub)) data.table() else {
    p <- pub[, .(n = .N,
                 ci = round(100 * mean(cover_in),  1),
                 co = round(100 * mean(cover_out), 1),
                 completeness_pct = round(100 * mean(observed / pmax(eventual, 1)), 1),
                 inc_actual = round(mean(eventual - observed), 2),
                 inc_pred   = round(mean(pmax(nowcast - observed, 0)), 2),
                 bias_pct   = round(100 * (exp(mean(log(pmax(nowcast, 1) /
                                                      pmax(eventual, 1)))) - 1), 1)),
             by = horizon][order(horizon)]
    setnames(p, c("ci", "co"), c(nm_in, nm_out))
    w <- scored[, .(n_withheld = sum(.withheld)), by = horizon]
    merge(p, w, by = "horizon", all.x = TRUE)[order(horizon)]
  }

  # ---- Same-week accuracy by cases reported so far -----------------------------
  # Checks the publishing floor (cfg$min_obs_nowcast). For each band of cases reported
  # by the as-of date, the nowcast's accuracy, and the error of the reported count,
  # which is what the display shows when it withholds the nowcast. bias_pct is as in
  # by_horizon_published. rel_wis is WIS divided by the eventual total (at least 1).
  rb <- scored[horizon == 0L]
  by_reported_band <- data.table()
  if (nrow(rb)) {
    lb <- sort(unique(c(0L, as.integer(report_bands), if (.mo > 0L) .mo)))
    lab <- c(ifelse(diff(lb) == 1L, as.character(head(lb, -1L)),
                    sprintf("%d-%d", head(lb, -1L), lb[-1L] - 1L)),
             sprintf("%d+", tail(lb, 1L)))
    rb[, band := cut(observed, c(lb, Inf), right = FALSE, labels = lab)]
    by_reported_band <- rb[, .(
        n               = .N,
        n_withheld      = sum(.withheld),
        median_eventual = median(eventual),
        ci              = round(100 * mean(cover_in),  1),
        co              = round(100 * mean(cover_out), 1),
        bias_pct        = round(100 * (exp(mean(log(pmax(nowcast, 1) /
                                                 pmax(eventual, 1)))) - 1), 1),
        mae_nowcast     = round(mean(abs(nowcast - eventual)), 2),
        mae_reported    = round(mean(abs(observed - eventual)), 2),
        rel_wis         = round(mean(wis / pmax(eventual, 1)), 2),
        pi_width        = round(mean(hi_out - lo_out), 1)),
      by = band][order(band)]
    setnames(by_reported_band, c("ci", "co"), c(nm_in, nm_out))
  }
  # Phase by horizon. by_horizon pools the phases and by_season_phase covers horizon 0
  # only. A pattern that depends on both shows up only here.
  by_phase_horizon <- data.table()
  if (!is.null(sm)) {
    ph <- copy(scored[in_season == TRUE & eventual > 0])
    if (nrow(ph)) {
      ph[, phase := .season_phase(week_ending, list(season_months = sm))]
      by_phase_horizon <- ph[!is.na(phase), .(
          n                = .N,
          completeness_pct = round(100 * mean(observed / eventual), 1),
          inc_actual       = round(mean(eventual - observed), 2),
          inc_pred         = round(mean(pmax(nowcast - observed, 0)), 2),
          bias_pct         = round(100 * (exp(mean(log(pmax(nowcast, 1) /
                                                    pmax(eventual, 1)))) - 1), 1)),
        by = .(phase, horizon)][order(phase, horizon)]
      # Many cells are small. Flag those too small to read as findings.
      thin <- by_phase_horizon[n < 10L, .N]
      if (thin)
        message("by_phase_horizon: ", thin, " of ", nrow(by_phase_horizon),
                " cells have n < 10; treat those rows as indicative only.")
    }
  }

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
       by_horizon_published = by_horizon_published,
       by_reported_band = by_reported_band,
       by_weekday_error = by_weekday_error,
       by_season_phase = by_season_phase,
       by_phase_horizon = by_phase_horizon,
       wis         = wis,
       eval_period = eval_period,
       levels      = lv,
       standard    = list(type = standard, days = if (standard == "final") cfg$eventual_days_final
                                              else cfg$eventual_days_provisional))
}

# ---- Coverage table: validate_cyc()$by_horizon formatted for the report, with headers
# naming the configured levels.
.age_label <- function(h) {
  if (h == 0L) "Same week (0 days)"
  else sprintf("%d week%s prior (%d days)", h %/% 7L, if (h %/% 7L == 1L) "" else "s", h)
}

# Caption sentence giving the diagnosis dates scored. Windows overlap, so it gives a
# date range instead of a count of weeks.
.eval_scope <- function(val) {
  ep <- val$eval_period
  if (is.null(ep)) return("")
  sprintf("Diagnosis dates %s to %s%s%s.",
          .us_date(ep$diag_from),
          .us_date(ep$diag_to),
          if (isTRUE(ep$season_only)) ", in season" else "",
          if (!is.null(val$standard$days))
            sprintf("; scored against cases reported within %d days of diagnosis", val$standard$days) else "")
}

# Prints a table with tabs between columns, for pasting into Word. For example, run
# for_word(validation_table(val)), paste, then use Insert > Table > Convert Text to Table.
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

validation_table <- function(val) {
  bh <- as.data.table(val$by_horizon)[order(horizon)]
  p  <- .pi_pct(.pi_levels(list(pi_levels = val$levels)))
  fp <- function(x) ifelse(is.na(x), "—",
                    ifelse(x == round(x), sprintf("%.0f%%", x), sprintf("%.1f%%", x)))
  out <- data.frame(
    `Horizon (days before the as-of date)` = vapply(bh$horizon, .age_label, character(1)),
    a = fp(bh[[sprintf("cover%d_pct", p[1])]]),
    b = fp(bh[[sprintf("cover%d_pct", p[2])]]),
    `Nowcasts scored (n)`      = as.character(bh$n),
    check.names = FALSE, stringsAsFactors = FALSE)
  names(out)[2:3] <- sprintf("%d%% prediction interval coverage (target ~%d%%)", p, p)
  out
}

# ---- Coverage figure: coverage by horizon against the targets (dashed), pooled
# (thick) and for each season (thin, when val spans more than one). Above target means
# the prediction intervals are wider than needed, and below means they are too narrow.
plot_validation <- function(val) {   # levels come from val (what was validated)
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    message("ggplot2 not available; skipping the validation figure."); return(invisible(NULL))
  }
  library(ggplot2)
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
  cols <- setNames(c("#e08214", "#2166ac"), lab)
  nom  <- data.table(level = factor(lab, levels = lab), y = pc)
  p <- ggplot(long, aes(horizon, coverage, colour = level)) +
    geom_hline(data = nom, aes(yintercept = y, colour = level), linetype = "dashed", linewidth = 0.4) +
    geom_text(data = nom, aes(x = max(long$horizon), y = y, label = "target", colour = level),
              vjust = 1.5, hjust = 1, size = 4.5, show.legend = FALSE)
  if (!is.null(yl)) {
    # Year labels at the left end, where the seasons are furthest apart, nudged apart
    # within each panel by one label height (7% of the y range) so they do not overlap.
    # White boxes keep the target line from striking through a label.
    gap  <- 0.07 * (104 - min(pc[1] - 5, floor(ymin / 5) * 5))
    ends <- yl[horizon == min(horizon)][order(level, coverage)]
    ends[, ylab := { y <- coverage; for (i in seq_along(y)[-1]) y[i] <- max(y[i], y[i - 1] + gap); y }, by = level]
    p <- p +
      geom_line(data = yl, aes(group = epiyear), colour = "grey60", linewidth = 0.4) +
      geom_label(data = ends, aes(y = ylab, label = epiyear), colour = "grey35", hjust = 1.15,
                 size = 4.2, fill = "white", label.size = 0, label.padding = unit(0.1, "lines"),
                 show.legend = FALSE)
  }
  p <- p +
    geom_line(linewidth = 0.9) +
    geom_point(size = 3.2) +
    geom_text(aes(label = sprintf("%.0f%%", coverage)), vjust = -1.0, size = 4.5, show.legend = FALSE) +
    facet_wrap(~ level, nrow = 1) +
    scale_colour_manual(values = cols, guide = "none") +
    scale_x_continuous(breaks = sort(unique(long$horizon)),
                       labels = function(h) ifelse(h == 0, "0\n(same week)", paste0(h, "\n(", h %/% 7L, "w prior)")),
                       expand = ggplot2::expansion(mult = c(if (is.null(yl)) 0.1 else 0.2, 0.1))) +
    scale_y_continuous(breaks = sort(unique(c(pc, seq(50, 100, 10)))),
                       limits = c(min(pc[1] - 5, floor(ymin / 5) * 5), 104)) +
    labs(x = "Horizon (days before the as-of date)",
         y = "Coverage (%)") +
    .theme_cyc(base_size = 16) +
    # Wide gap between panels so the two-line horizon labels at the edges do not meet.
    theme(panel.grid.minor = element_blank(), panel.spacing.x = unit(1.5, "lines"))
  title <- "Prediction interval coverage by horizon"
  caption <- paste0(sprintf("Share of 7-day periods whose eventual total fell inside the %d%% and %d%% ", pc[1], pc[2]),
                    "prediction intervals, by horizon",
                    if (!is.null(yl)) ": all seasons pooled (colored) and each season (grey, labeled)," else ",",
                    " against the targets (dashed). ", .eval_scope(val),
                    if (n_missing) paste0(" Coverage is not shown where it could not be computed; ",
                                          "those horizons had no estimable prediction interval."))
  list(plot = p, title = title, caption = caption)
}

# ---- WIS table: mean WIS by horizon, with each component's share.
wis_table <- function(val) {
  w  <- as.data.table(val$wis)[order(horizon)]
  sh <- function(x) sprintf("%.0f%%", 100 * x / w$wis)
  data.frame(
    `Horizon (days before the as-of date)` = vapply(w$horizon, .age_label, character(1)),
    `Mean WIS`                 = sprintf("%.2f", w$wis),
    `Dispersion`               = sh(w$dispersion),
    `Overprediction`           = sh(w$overprediction),
    `Underprediction`          = sh(w$underprediction),
    check.names = FALSE, stringsAsFactors = FALSE)
}

# ---- Publishing floor table: validate_cyc()$by_reported_band formatted for the
# report. One row per band of cases reported by the as-of date, same-week horizon.
reported_band_table <- function(val) {
  b <- as.data.table(val$by_reported_band)
  if (!nrow(b)) return(data.frame())
  p  <- .pi_pct(.pi_levels(list(pi_levels = val$levels)))
  fp <- function(x) ifelse(x == round(x), sprintf("%.0f%%", x), sprintf("%.1f%%", x))
  out <- data.frame(
    `Cases reported by the as-of date` = as.character(b$band),
    `Same-week nowcasts (n)`           = as.character(b$n),
    `Withheld by the display`          = ifelse(b$n_withheld == b$n, "Yes",
                                         ifelse(b$n_withheld == 0L, "No", "Some")),
    `Median eventual total`            = sprintf("%g", b$median_eventual),
    a = fp(b[[sprintf("cover%d_pct", p[1])]]),
    c = fp(b[[sprintf("cover%d_pct", p[2])]]),
    `Nowcast bias`                     = sprintf("%+.0f%%", b$bias_pct),
    `Mean absolute error, nowcast (cases)`        = sprintf("%.1f", b$mae_nowcast),
    `Mean absolute error, reported count (cases)` = sprintf("%.1f", b$mae_reported),
    `Mean WIS / eventual total`        = sprintf("%.2f", b$rel_wis),
    d = sprintf("%.1f", b$pi_width),
    check.names = FALSE, stringsAsFactors = FALSE)
  names(out)[5:6] <- sprintf("%d%% prediction interval coverage (target ~%d%%)", p, p)
  names(out)[11]  <- sprintf("Mean %d%% prediction interval width (cases)", p[2])
  out
}

# ---- WIS figure: WIS decomposition by horizon (stacked bars, lower is better).
plot_wis_validation <- function(val) {   # not plot_wis: scoringutils exports that name
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    message("ggplot2 not available; skipping the WIS figure."); return(invisible(NULL))
  }
  library(ggplot2)
  w <- as.data.table(val$wis)[order(horizon)]
  long <- data.table::melt(
    w, id.vars = "horizon",
    measure.vars = c("dispersion", "overprediction", "underprediction"),
    variable.name = "component", value.name = "score")
  long[, component := factor(component,
        levels = c("underprediction", "overprediction", "dispersion"),
        labels = c("Underprediction", "Overprediction", "Dispersion"))]
  cols <- c(Dispersion = "#4575b4", Overprediction = "#d73027", Underprediction = "#fc8d59")
  p <- ggplot(long, aes(factor(horizon), score, fill = component)) +
    geom_col(width = 0.65) +
    scale_fill_manual(values = cols, name = NULL, breaks = names(cols)) +
    scale_x_discrete(labels = function(h)
      ifelse(h == "0", "0\n(same week)", paste0(h, "\n(", as.integer(h) %/% 7L, "w prior)"))) +
    labs(x = "Horizon (days before the as-of date)",
         y = "Mean WIS (stacked components)") +
    .theme_cyc(base_size = 16) +
    theme(panel.grid.minor = element_blank(), legend.position = "bottom")
  title <- "Weighted interval score (WIS) decomposition by horizon"
  caption <- paste("Mean WIS (lower is better), split into interval width (dispersion),",
                   "over-prediction, and under-prediction.", .eval_scope(val))
  list(plot = p, title = title, caption = caption)
}

# ---- Run-day figure: completeness at run time, WIS, bias, and MAE by run day (in
# season, same-week horizon). Look for a smooth pattern across days. Each day's sample
# is small and overlaps the others, so the single best day is partly luck.
plot_weekday_diagnostics <- function(val) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    message("ggplot2 not available; skipping weekday diagnostics."); return(invisible(NULL))
  }
  library(ggplot2)
  bw <- as.data.table(val$by_weekday_error)
  if (!nrow(bw)) { message("No same-week nowcasts to show by run day."); return(invisible(NULL)) }
  labs4 <- c(completeness_pct = "Reported at run time (% of eventual)",
             wis              = "Mean WIS (lower is better)",
             bias_pct         = "Bias (%; + = nowcast runs high)",
             mae              = "MAE (cases)")
  long <- data.table::melt(bw, id.vars = "weekday",
                           measure.vars = names(labs4),
                           variable.name = "metric", value.name = "value")
  long[, metric := factor(labs4[as.character(metric)], levels = unname(labs4))]
  p <- ggplot(long, aes(weekday, value)) +
    geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
    geom_col(fill = "#1f6cb0", width = 0.68) +
    facet_wrap(~ metric, scales = "free_y") +
    labs(x = "Run day (reports included through the previous day)", y = NULL) +
    .theme_cyc(base_size = 16) +
    theme(panel.grid.minor = element_blank())
  n_runs <- if (length(unique(bw$n)) == 1L) as.character(bw$n[1]) else
              sprintf("%d to %d", min(bw$n), max(bw$n))
  title <- "Nowcast quality by run day"
  caption <- paste0("Same-week horizon, by run day; a run uses reports through the day before.",
                    if (bw$scope[1] == "all") " All weeks, in and out of season." else "",
                    " Each bar averages the ", n_runs, " runs made on that weekday across the ",
                    "scored seasons. Nowcasts made on consecutive days cover overlapping 7-day ",
                    "periods, so the bars are not independent: read the pattern across days rather ",
                    "than any single day. ", .eval_scope(val))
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
    # Strip colour codes before keying and before extracting numbers.
    txt <- trimws(gsub("\033\\[[0-9;]*[A-Za-z]", "", txt))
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
# as a settings change does. Their code is hashed without comments, so only code
# changes count.
.HISTORY_FNS <- c(".cyc_extract_horizons", ".cyc_asof_draws", ".with_seed", ".bnc_daily_draws",
                  ".cyc_horizon_history", ".cyc_eventual", ".cyc_horizons",
                  ".cyc_full_triangle", ".cyc_snapshot",
                  ".trim_to_recent", ".hist_rows")

# The baselinenowcast version is part of the cache key, since versions can differ in
# output.
.bnc_version <- function() {
  tryCatch(as.character(utils::packageVersion("baselinenowcast")),
           error = function(e) NA_character_)
}
# Fingerprint of the history-building functions as written in the two files. It
# catches a session whose loaded code is out of date.
.source_fingerprint <- function(path = c("cyc_nowcast.R", "cyc_evaluation.R")) {
  if (!all(file.exists(path))) return(NA_character_)
  tryCatch({
    e <- new.env(parent = globalenv())
    for (p in path) {
      s   <- readLines(p, warn = FALSE)
      # Assembled from pieces so this line can't match itself as the RUN marker.
      cut <- grep(paste0("RUN", "  --"), s)[1]
      if (is.na(cut)) return(NA_character_)
      suppressWarnings(suppressMessages(
        eval(parse(text = paste(s[1:(cut - 2L)], collapse = "\n")), envir = e)))
    }
    .history_fingerprint(get(".HISTORY_FNS", envir = e), env = e)
  }, error = function(err) NA_character_)
}

# Warn if the session's definitions differ from the files'.
.warn_if_stale_session <- function(path = c("cyc_nowcast.R", "cyc_evaluation.R")) {
  fp_file <- .source_fingerprint(path)
  if (is.na(fp_file)) return(invisible(FALSE))
  if (identical(fp_file, .history_fingerprint())) return(invisible(FALSE))
  warning(immediate. = TRUE, call. = FALSE,
    "Stale session: the history-building functions loaded in this session do not ",
    "match ", paste(path, collapse = " and "), ". You are about to rebuild with code ",
    "that is not what the files say. Restart R and run the files again -- re-running ",
    "them in this session will not remove functions that were deleted from them.")
  invisible(TRUE)
}

# A summary of the input data that changes if any record is added, removed, or
# changed: row count, total count, date ranges, and count-weighted date sums.
.data_fingerprint <- function(dt) {
  d <- as.data.table(dt)
  paste(nrow(d), sum(as.numeric(d$count)),
        min(d$reference_date), max(d$reference_date), min(d$report_date), max(d$report_date),
        sum(as.numeric(d$count) * as.integer(d$reference_date)),
        sum(as.numeric(d$count) * as.integer(d$report_date)), sep = "|")
}

# Builds the past nowcasts or loads them from the cache, for validate_cyc() to score.
# Used only by the evaluation, never by the routine nowcast.
get_cyc_fit <- function(dt, cfg, draws_fn = .bnc_daily_draws) {
  dfp_now <- .data_fingerprint(dt)
  if (!cfg$rebuild && file.exists(cfg$cache_file)) {
    cached <- readRDS(cfg$cache_file)
    # A change to the data, any setting that shapes the history, the code that builds
    # it, the package version, or the seed invalidates the cache.
    fp_now  <- .history_fingerprint()
    ver_now <- .bnc_version()
    cache_ok <- identical(cached$data_fingerprint, dfp_now) &&
                identical(as.integer(cached$max_delay),    as.integer(cfg$max_delay)) &&
                identical(as.integer(cached$scale_factor), as.integer(cfg$scale_factor)) &&
                isTRUE(all.equal(cached$prop_delay, cfg$prop_delay)) &&
                identical(cached$code_fingerprint, fp_now) &&
                identical(cached$bnc_version, ver_now) &&
                identical(as.integer(cached$seed), as.integer(cfg$seed)) &&
                identical(as.integer(cached$draws), as.integer(cfg$draws)) &&
                isTRUE(all.equal(cached$pi_levels, .pi_levels(cfg))) &&
                identical(as.integer(cached$eventual_days_provisional), as.integer(cfg$eventual_days_provisional)) &&
                identical(as.integer(cached$eventual_days_final), as.integer(cfg$eventual_days_final))
    if (cache_ok) {
      message("Using cached past nowcasts (", cfg$cache_file, ").")
      return(cached)
    }
    chg <- c(if (!identical(cached$data_fingerprint, dfp_now))
               if (is.null(cached$data_fingerprint)) "cache predates the data fingerprint"
               else "the input data changed",
             if (!identical(as.integer(cached$max_delay), as.integer(cfg$max_delay)))
               sprintf("max_delay %s -> %s", cached$max_delay, cfg$max_delay),
             if (!identical(as.integer(cached$scale_factor), as.integer(cfg$scale_factor)))
               sprintf("scale_factor %s -> %s", cached$scale_factor, cfg$scale_factor),
             if (!isTRUE(all.equal(cached$prop_delay, cfg$prop_delay)))
               sprintf("prop_delay %s -> %s", cached$prop_delay, cfg$prop_delay),
             if (is.null(cached$code_fingerprint))
               "cache predates the code fingerprint"
             else if (!identical(cached$code_fingerprint, fp_now))
               paste("the history-building code changed (",
                     paste(.HISTORY_FNS, collapse = ", "), ")"),
             if (!is.null(cached$bnc_version) &&
                 !identical(cached$bnc_version, ver_now))
               sprintf("baselinenowcast %s -> %s", cached$bnc_version, ver_now),
             if (!identical(as.integer(cached$seed), as.integer(cfg$seed)))
               sprintf("seed %s -> %s",
                       if (is.null(cached$seed)) "none" else cached$seed,
                       if (is.null(cfg$seed)) "none" else cfg$seed),
             if (!identical(as.integer(cached$draws), as.integer(cfg$draws)))
               sprintf("draws %s -> %s",
                       if (is.null(cached$draws)) "none" else cached$draws, cfg$draws),
             if (!isTRUE(all.equal(cached$pi_levels, .pi_levels(cfg))))
               sprintf("pi_levels %s -> %s",
                       if (is.null(cached$pi_levels)) "none" else paste(cached$pi_levels, collapse = "/"),
                       paste(.pi_levels(cfg), collapse = "/")),
             if (!identical(as.integer(cached$eventual_days_provisional), as.integer(cfg$eventual_days_provisional)))
               sprintf("eventual_days_provisional %s -> %s",
                       if (is.null(cached$eventual_days_provisional)) "none" else cached$eventual_days_provisional,
                       cfg$eventual_days_provisional),
             if (!identical(as.integer(cached$eventual_days_final), as.integer(cfg$eventual_days_final)))
               sprintf("eventual_days_final %s -> %s",
                       if (is.null(cached$eventual_days_final)) "none" else cached$eventual_days_final,
                       cfg$eventual_days_final))
    message("The cached history is out of date (",
            paste(chg, collapse = "; "), "), so a full rebuild is required.")
  }
  .warn_if_stale_session()
  message("Rebuilding the past nowcasts (the slow step)...")
  .mt   <- .tally_messages(.cyc_horizon_history(dt, cfg, draws_fn))
  hist  <- .mt$value
  .print_msg_tally(.mt$tally)
  # Both eventual totals. Weeks old enough for the provisional total are kept, and
  # `eventual` (the final total) stays NA until the week is eventual_days_final old.
  tr_rt <- setnames(.cyc_eventual(dt, cfg, cfg$eventual_days_provisional), "eventual", "eventual_provisional")
  hist  <- merge(hist, tr_rt, by = "week_ending")
  hist  <- merge(hist, .cyc_eventual(dt, cfg, cfg$eventual_days_final), by = "week_ending", all.x = TRUE)
  hist  <- .add_season(hist, cfg)                 # mark in-season rows
  fit   <- list(
                history      = hist,
                horizons     = .cyc_horizons(cfg),
                season_months = cfg$season_months,
                max_delay    = cfg$max_delay,
                scale_factor = cfg$scale_factor,
                prop_delay   = cfg$prop_delay,
                code_fingerprint = .history_fingerprint(),
                bnc_version = .bnc_version(),
                seed         = cfg$seed,
                draws        = cfg$draws,
                pi_levels    = .pi_levels(cfg),
                eventual_days_provisional = cfg$eventual_days_provisional,
                eventual_days_final    = cfg$eventual_days_final,
                data_fingerprint    = dfp_now)
  saveRDS(fit, cfg$cache_file)
  fit
}

# ===========================================================================
# SEASON REVIEW (after the season). One season against the others, week by week:
# cases, reporting delay, and nowcast accuracy on a shared MMWR-week axis.
#
# Weekly reporting measures from the case data at the `days` standard. Counts cases
# reported within `days` of diagnosis, in weeks at least `days` old. Weeks are MMWR
# weeks (Sunday to Saturday), in season by their Wednesday. Mean delay is averaged over
# cases. pct_late is the share reported after cfg$eventual_days_provisional days.
.weekly_reporting <- function(dt, cfg, days) {
  x <- dt[report_date >= reference_date][, delay := as.integer(report_date - reference_date)]
  x <- x[delay <= days]
  x[, sat := reference_date + (6L - as.integer(format(reference_date, "%w")))]
  x <- x[sat + days <= max(dt$report_date) & .in_season(sat, cfg)]
  x[, .(cases = as.numeric(sum(count)), mean_delay = sum(delay * count) / sum(count),
        pct_7 = 100 * sum(count[delay <= 7]) / sum(count),
        pct_late = 100 * sum(count[delay > cfg$eventual_days_provisional]) / sum(count)),
    by = .(year = .mmwr_year(.win_wed(sat)), week = .mmwr_week(.win_wed(sat)))]
}

# `val` is validate_cyc() over every season to show, with standard = "final" so that
# cases, delays, and scores share one standard. Log-scale WIS is averaged over the daily
# nowcasts whose 7-day window ends in each MMWR week, separately for each horizon.
plot_season_review <- function(dt, val, cfg, focus_year = cfg$holdout_year,
                               horizons = c(0L, 7L)) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    message("ggplot2 not available; skipping the season review."); return(invisible(NULL))
  }
  library(ggplot2)
  days <- val$standard$days
  if (is.null(days) || !identical(val$standard$type, "final"))
    stop("val must be scored with standard = \"final\" (", cfg$eventual_days_final,
         " days), so cases, delays and scores share one standard.")
  wr  <- .weekly_reporting(as.data.table(dt), cfg, days)
  sc  <- as.data.table(val$scores)[horizon %in% horizons]
  sc[, sat := week_ending + (6L - as.integer(format(week_ending, "%w")))]
  # Only weeks with all 7 daily windows scored. Weeks at the edges would average fewer
  # days.
  ws  <- sc[, .(wis_log = mean(wis_log), n_days = .N),
            by = .(year = .mmwr_year(.win_wed(sat)), week = .mmwr_week(.win_wed(sat)), horizon)]
  ws  <- ws[n_days == 7L][, n_days := NULL]
  hz_lab <- function(h) ifelse(h == 0, "WIS on log-transformed counts, same week (0 days)",
                               sprintf("WIS on log-transformed counts, %d week%s prior (%d days)", h %/% 7L,
                                       ifelse(h %/% 7L == 1L, "", "s"), h))
  m_lab <- c(cases = sprintf("Weekly cases (reported within %d days)", days),
             mean_delay = "Mean reporting delay (days)",
             pct_7 = "% reported within 7 days",
             pct_late = sprintf("%% reported %d to %d days after diagnosis",
                                cfg$eventual_days_provisional + 1L, days),
             setNames(hz_lab(horizons), paste0("wis_", horizons)))
  long <- rbind(
    melt(wr, id.vars = c("year", "week"), variable.name = "measure", value.name = "value"),
    ws[, .(year, week, measure = paste0("wis_", horizon), value = wis_log)])
  long <- long[year %in% unique(c(cfg$train_years, focus_year))]
  long[, measure := factor(m_lab[as.character(measure)], levels = m_lab)]

  long[, year := factor(year)]
  foc <- long[year == focus_year]; oth <- long[year != focus_year]
  # Earlier seasons in muted colors and the focus season in blue, in one legend.
  yrs   <- levels(long$year); prev <- setdiff(yrs, as.character(focus_year))
  muted <- c("#9c964a", "#b08968", "#8e7c9c", "#6f9e8f", "#c2a35a", "#7d9aa8")
  pal   <- c(setNames(muted[seq_along(prev) %% length(muted) + 1L], prev),
             setNames("#2166ac", as.character(focus_year)))
  lw    <- ifelse(names(pal) == as.character(focus_year), 1.1, 0.4)
  # Fixed ranges: 0 to 100 for % within 7 days, and 0 to 0.5 for both WIS panels so the
  # horizons compare directly.
  span <- rbind(
    data.table(measure = m_lab[["pct_7"]], value = c(0, 100)),
    data.table(measure = rep(m_lab[paste0("wis_", horizons)], each = 2), value = c(0, 0.5)))
  span[, `:=`(measure = factor(measure, levels = m_lab), week = min(long$week))]
  # Whole-number ticks except on the small-valued WIS panels.
  brk <- function(lim) { b <- pretty(lim); if (diff(lim) < 3) return(b)
                         b <- b[b == round(b)]; if (length(b) >= 2) b else seq(ceiling(lim[1]), floor(lim[2])) }
  why <- paste0("Lines begin and end at different weeks because the season's MMWR weeks differ by year; ",
                sprintf("the latest weeks need %d days of reports (data through %s); ", days,
                        .us_date(max(as.data.table(dt)$report_date))),
                "nowcasts start only once enough history exists and cannot be produced while the delay ",
                "window holds no same-day report; and a week's WIS is shown only when all seven daily ",
                "nowcasts were scored.")
  title <- sprintf(paste0("Weekly cyclosporiasis case counts, reporting delay, and nowcast accuracy, ",
                          "New York City, %d vs. %s"), focus_year,
                   paste(range(as.integer(prev)), collapse = "–"))
  caption <- paste("WIS is computed on log(count + 1), which measures relative rather than absolute",
                "error; the +1 lets weeks with zero cases be scored. Lower is better; each point",
                "averages the week's daily nowcasts.", .eval_scope(val), why)

  p <- ggplot(foc, aes(week, value, colour = year)) +
    geom_blank(data = span, inherit.aes = FALSE, aes(week, value)) +
    geom_line(data = oth, aes(group = year), linewidth = 0.4) +
    geom_line(linewidth = 1.1) +
    geom_point(size = 2) +
    facet_wrap(~ measure, ncol = 1, scales = "free_y") +
    scale_colour_manual(values = pal, breaks = yrs, name = NULL,
                        guide = guide_legend(override.aes = list(linewidth = lw[match(yrs, names(pal))]))) +
    scale_y_continuous(breaks = brk) +
    scale_x_continuous(breaks = seq(2 * floor(min(long$week) / 2), max(long$week), by = 2),
                       minor_breaks = seq(min(long$week), max(long$week), by = 1),
                       expand = expansion(mult = c(0.02, 0.02))) +
    labs(x = "MMWR week of diagnosis", y = NULL) +
    .theme_cyc(base_size = 16) +
    # One-row legend above the panels at the right, and bold panel titles on white.
    theme(legend.position = "top", legend.justification = "right",
          legend.direction = "horizontal", legend.margin = margin(0, 0, 0, 0),
          legend.background = element_blank(), legend.key = element_blank(),
          strip.background = element_blank(),
          strip.text = element_text(face = "bold", hjust = 0, size = 15),
          panel.grid.minor = element_blank())
  list(plot = p, title = title, caption = caption,
       data = dcast(long, year + week ~ measure, value.var = "value"))
}

# Post-season flipbook: the nowcast as of one day each week across a whole season, against
# the final eventual totals (cfg$eventual_days_final), which were known only after the
# season. Each frame uses only the reports received by its as-of date. Frames fall on
# `weekday` (0 = Sunday), by default the weekday of cfg$asof, and the x-axis spans the
# whole season in every frame. The static grid shows `n_grid` evenly spaced frames, and
# the GIF shows them all. Writes files only when asked.
make_postseason_flipbook <- function(dt, cfg, year = cfg$holdout_year, n_grid = 6L,
                                     weekday = if (is.null(cfg$asof)) 2L else as.integer(format(as.Date(cfg$asof), "%w")),
                                     draws_fn = .bnc_daily_draws, gif_file = NULL, grid_file = NULL,
                                     save_gif = FALSE, save_grid = FALSE, fps = 1.4) {
  dt   <- as.data.table(dt)
  days <- as.integer(cfg$eventual_days_final)
  sm   <- as.integer(cfg$season_months)
  first <- as.Date(sprintf("%d-%02d-01", year, sm[1]))
  last  <- as.Date(sprintf("%d-%02d-01", year + (sm[2] == 12L), sm[2] %% 12L + 1L)) - 1L
  # Frame dates: every `weekday` whose 7-day period lies inside the season and whose
  # final eventual total is already known.
  ends <- seq(first + 6L, last, by = "day")
  ends <- ends[as.integer(format(ends, "%w")) == weekday]
  eventual <- .cyc_eventual(dt, cfg, days)[week_ending %in% ends]
  ends <- ends[ends %in% eventual$week_ending]
  if (length(ends) < 2L) {
    message("No post-season flipbook for ", year, ": fewer than two weeks have a final ",
            "eventual total (reports through ", .us_date(max(dt$report_date)), ").")
    return(invisible(NULL))
  }
  xlim <- range(ends)
  frames <- lapply(ends, function(a)
    as.data.table(cyc_weekly_bins(dt, cfg, asof = a, n_bins = as.integer(a - xlim[1]) %/% 7L + 1L,
                                   draws_fn = draws_fn))[week_ending >= xlim[1]])
  ymax <- max(eventual$eventual, unlist(lapply(frames, function(b) b[type == "nowcast", hi_out])), na.rm = TRUE)
  ylim <- c(0, ymax * 1.05)
  nc_lab <- .fb_nc_lab(cfg)
  plots <- Map(function(a, b) .cyc_flipbook_frame_plot(a, b, eventual, xlim, ylim, nc_lab), ends, frames)

  # The grid starts at the first frame whose nowcast weeks all fall inside the season, since
  # earlier frames show too little of the nowcast.
  k0   <- min(length(.cyc_horizons(cfg)), length(ends))
  pick <- unique(round(seq(k0, length(ends), length.out = min(n_grid, length(ends) - k0 + 1L))))
  allf <- rbindlist(Map(function(a, b) { b <- copy(b); b[, asof := a]; b }, ends[pick], frames[pick]))
  tr   <- rbindlist(lapply(ends[pick], function(a) { t <- copy(eventual); t[, asof := a]; t }))
  grid <- .cyc_flipbook_grid_plot(allf, tr, xlim, ylim, nc_lab)

  if (isTRUE(save_gif)  && is.null(gif_file))  gif_file  <- sprintf("cyc_flipbook_postseason_%d.gif", year)
  if (isTRUE(save_grid) && is.null(grid_file)) grid_file <- sprintf("cyc_flipbook_postseason_grid_%d.png", year)
  if (!is.null(gif_file)) {
    if (requireNamespace("gifski", quietly = TRUE)) {
      tmp <- file.path(tempdir(), sprintf("cycpost_%02d.png", seq_along(plots)))
      for (i in seq_along(plots))
        ggplot2::ggsave(tmp[i], plots[[i]], width = 8, height = 4.5, dpi = 110)
      gifski::gifski(tmp, gif_file, width = 880, height = 495, delay = 1 / fps, progress = FALSE)
      message("Wrote post-season flipbook GIF: ", gif_file)
    } else message("`gifski` not installed; skipping GIF (install.packages('gifski')).")
  }
  if (!is.null(grid_file)) {
    ggplot2::ggsave(grid_file, grid, width = 11, height = 6.5, dpi = 130)
    message("Wrote post-season flipbook grid: ", grid_file)
  }
  title <- sprintf("Weekly nowcasts across the %d season compared with the final eventual totals", year)
  caption <- sprintf(paste0("Each panel shows the nowcast made on one date (the panel label) from the reports ",
                            "received by then, with the cases reported by then and each 7-day period's ",
                            "eventual total. The eventual total counts cases reported within %d days of ",
                            "diagnosis and was known only after the season. The panels are %d of the %d ",
                            "weekly nowcasts made from %s to %s, evenly spaced from %s. The animated ",
                            "version shows all of them."),
                     days, length(pick), length(ends), .us_date(xlim[1]), .us_date(xlim[2]),
                     .us_date(ends[pick[1]]))
  invisible(list(plot = grid, title = title, caption = caption, plots = plots, asof_dates = ends,
                 eventual = eventual, xlim = xlim, ylim = ylim))
}

# ===========================================================================
# NUMBERS QUOTED IN THE BRIEF (from the evaluation). Each number the brief takes from
# the data, one row per number, labeled with its topic and statement. brief_asof is
# the date the brief is written as of, used for the current nowcast (one model call).
brief_numbers <- function(fit, dt, cfg, brief_asof = NULL) {
  dt <- as.data.table(dt); h <- fit$history
  c80 <- sprintf("cover%d_pct", .pi_pct(.pi_levels(cfg))[2])
  out <- list()
  add <- function(topic, statement, value)
    out[[length(out) + 1L]] <<- data.table(topic = topic, statement = statement,
                                           value = as.character(value))
  pct <- function(x) sprintf("%.1f%%", x)
  val <- function(...) suppressWarnings(suppressMessages(validate_cyc(h, cfg, season_only = TRUE, ...)))

  # The nowcast as of the brief's date.
  if (!is.null(brief_asof)) {
    b <- suppressMessages(cyc_weekly_bins(dt, cfg, as.Date(brief_asof)))
    if (!is.null(attr(b, "no_nowcast"))) {
      add("current nowcast", "no nowcast as of the brief's date", attr(b, "no_nowcast"))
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
  add("training seasons", "interval-width share of WIS, same week", pct(100 * w[horizon == 0, dispersion / wis]))
  add("training seasons", "under-prediction share of WIS, 1 week prior", pct(100 * w[horizon == 7, underprediction / wis]))
  we <- as.data.table(vt$by_weekday_error)
  wkend <- as.character(we$weekday) %in% c("Sat", "Sun")
  add("run day", "run day with the highest WIS", as.character(we[which.max(wis), weekday]))
  add("run day", "mean WIS, weekend vs weekday runs", sprintf("%.2f vs %.2f", mean(we$wis[wkend]), mean(we$wis[!wkend])))
  add("run day", "mean bias, weekend vs weekday runs",
      sprintf("%+.1f%% vs %+.1f%%", mean(we$bias_pct[wkend]), mean(we$bias_pct[!wkend])))
  add("method", "delay window, adopted setting (diagnosis dates)",
      floor(cfg$prop_delay * cfg$scale_factor * cfg$max_delay))

  # The holdout season, at both standards.
  hy <- cfg$holdout_year
  vr <- val(years = hy)
  vf <- val(years = hy, standard = "final")
  for (hz in c(0L, 7L))
    add("holdout season", sprintf("%d 80%% coverage, %s, %d-day standard", hy,
                      if (hz == 0L) "same week" else "1 week prior", cfg$eventual_days_provisional),
        pct(as.data.table(vr$by_horizon)[horizon == hz][[c80]]))
  m7 <- as.data.table(vr$scores)[horizon == 7L]
  add("holdout season", sprintf("1 week prior, %d-day standard: nowcasts scored", cfg$eventual_days_provisional),
      nrow(m7))
  add("holdout season", sprintf("1 week prior, %d-day standard: misses above / below the 80%% prediction interval", cfg$eventual_days_provisional),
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
  # The late reports per 7-day total are the same at every horizon, so one row reports them
  # (as a range if they ever differ).
  lr <- range(lt$late)
  add("holdout season", sprintf("cases per 7-day total reported days %d-%d", cfg$eventual_days_provisional + 1L,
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
    add("holdout season", sprintf("%% of cases reported days %d-%d, %s", cfg$eventual_days_provisional + 1L,
                      cfg$eventual_days_final, ls$grp[i]), pct(ls$late[i]))
  rbindlist(out)
}

# ===========================================================================
# RUN  -- first run cyc_nowcast.R (at least through Step 1, which loads the data),
# then everything above once. Before the season, score the training seasons. After
# it, score the holdout season too.
# ===========================================================================
if (!exists("dt_cyc"))
  stop("No case data loaded: run cyc_nowcast.R first (at least through Step 1).")

## ---- Step 1: past nowcasts (cached) --------------------------------------------
# Loads cyc_fit_cache.rds. It is rebuilt (the slow step, which can take an hour or more)
# when the data, settings, or code changed, or when CFG$rebuild is TRUE.
fit_cyc <- get_cyc_fit(dt_cyc, CFG)

## ---- Step 2: the training seasons -------------------------------------------
# The seasons the parameters were chosen on (in sample), at the provisional standard.
val_tr <- validate_cyc(fit_cyc$history, CFG, years = CFG$train_years, season_only = TRUE)
print(val_tr$eval_period)         # diagnosis-date span of what was scored
## By horizon. Columns:
##   n: nowcasts scored
##   cover50_pct, cover80_pct: % of eventual totals inside the 50% and 80% prediction
##     intervals
##   completeness_pct: % of the eventual total reported by the as-of date
##   inc_actual, inc_pred: cases still to come, actual and nowcast
##   n_withheld: same-week nowcasts the display withholds (fewer than
##     CFG$min_obs_nowcast cases reported)
print(val_tr$by_horizon)
print(val_tr$by_year_horizon)     # the coverage, by season
## Published periods only (what readers see). bias_pct is the geometric mean of
## nowcast / eventual total, minus 1 (positive means the nowcast runs high). Read this
## with by_horizon. If n_withheld is large, good numbers here may only mean the hard
## periods were withheld, and the brief should say so.
print(val_tr$by_horizon_published)
## Same-week horizon by cases reported so far, to check the publishing floor
## (CFG$min_obs_nowcast). The reported count's error is what readers get when the
## nowcast is withheld. A floor is supported where the nowcast is biased or no more
## accurate than the reported count. Daily as-of dates overlap, so n overstates the
## evidence.
print(val_tr$by_reported_band)
reported_band_table(val_tr)
# for_word(reported_band_table(val_tr))   # to paste into Word
## Mean WIS and its parts, in cases. Dispersion is the prediction interval width.
## Overprediction and underprediction measure how far the eventual total falls below
## or above the prediction intervals.
print(val_tr$wis)
## Same-week horizon by run day. completeness_pct, wis, and bias_pct are as above, and
## mae is the mean absolute error in cases. Judge the shape across days.
print(val_tr$by_weekday_error)
fig_coverage <- plot_validation(val_tr);          fig_coverage$plot; print_caption(fig_coverage)
fig_wis      <- plot_wis_validation(val_tr);      fig_wis$plot;      print_caption(fig_wis)
fig_runday   <- plot_weekday_diagnostics(val_tr); fig_runday$plot;   print_caption(fig_runday)
# ggplot2::ggsave("cyc_coverage_by_horizon.png", fig_coverage$plot, width = 9, height = 5, dpi = 130)
# ggplot2::ggsave("cyc_wis_by_horizon.png",      fig_wis$plot,      width = 8, height = 5, dpi = 130)
# ggplot2::ggsave("cyc_run_day.png",            fig_runday$plot,   width = 9, height = 6, dpi = 130)
## Season phase (early, mid, and late thirds of the season), with the columns above.
## mean_eventual is the mean eventual total. A phase with mean_eventual near zero
## suggests season_months is too wide.
print(val_tr$by_season_phase)
print(val_tr$by_phase_horizon)    # the same, by phase and horizon

## ---- Step 3: the holdout season, post-season ------------------------------------
# Every season scored at the final (30-day) standard. Shows cases, reporting delay,
# and log-scale WIS by MMWR week, with the holdout season against the rest.
val_all <- validate_cyc(fit_cyc$history, CFG, years = c(CFG$train_years, CFG$holdout_year),
                        season_only = TRUE, standard = "final")
rev <- plot_season_review(dt_cyc, val_all, CFG); rev$plot; print_caption(rev)
# The publishing floor check (as in Step 2) for every season, at the final standard.
reported_band_table(val_all)
# ggplot2::ggsave("cyc_season_review.png", rev$plot, width = 9, height = 12, dpi = 130)
# Post-season flipbook: one nowcast per week of the season against the final eventual
# totals (one model call per frame).
fb_post <- make_postseason_flipbook(dt_cyc, CFG); fb_post$plot; print_caption(fb_post)
# for (p in fb_post$plots) print(p)    # page through every frame
# make_postseason_flipbook(dt_cyc, CFG, save_gif = TRUE, save_grid = TRUE)

## ---- Step 4: numbers quoted in the brief ---------------------------------------
# Every number the brief takes from this evaluation, labeled by topic. The current nowcast
# is as of July 14, 2026, the date the brief's real-time sections are written as of.
bn <- brief_numbers(fit_cyc, dt_cyc, CFG, brief_asof = as.Date("2026-07-14"))
print(bn, nrows = 200)
