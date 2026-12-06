# =============================================================================
# To check how accurate the nowcasts would have been, this script rebuilds the nowcast
# that would have been made on each in-season day, using only the reports available
# then, and compares each with its eventual total. Run it before the season to check the
# settings on the past seasons. Run it after the season to evaluate that season and to
# split each nowcast's error into sources, such as late reports and changes in reporting
# delays.
#
# Uses the settings, functions, and data loaded by nowcast.R. Run that file first.
# =============================================================================

if (!exists("CFG") || !exists(".cyc_asof_draws"))
  stop("Run nowcast.R first. This script uses its settings and functions.")
suppressWarnings(suppressMessages({ library(scoringutils); library(patchwork) }))

# ---------------------------------------------------------------------------
# FUNCTIONS
# ---------------------------------------------------------------------------

# Past nowcasts. For each past as-of date, one model call gives every horizon as the
# display would have shown it then. Stores the weekday of the as-of date.
# validate_cyc() converts it to the run day. The "asof_status" attribute has one row per
# as-of date, with whether a nowcast was made, the reason if not, and the number of
# retrospective nowcasts the settings specify (n_retro_expected) and made (n_retro_used).
.cyc_horizon_history <- function(dt, cfg, draws_fn = .bnc_daily_draws) {
  # The first as-of date with the amount of past data the settings require.
  first <- .first_full_asof(dt, cfg)
  # The last as-of date is the last reference date the data cover. Reports after it still
  # count toward the eventual totals.
  last  <- .record_end(cfg, max(dt$report_date))
  if (first > last)
    stop("The data are too short to evaluate. The first as-of date with the amount of past data ",
         "the settings require is ", .us_date(first), ", after the last ", cfg$reference_label, " the data ",
         "cover (", .us_date(last), "). Start the data earlier, or use a smaller scale_factor.")
  asof_dates <- seq(as.Date(first), as.Date(last), by = "day")
  # The evaluation covers the nowcasts run in season, on as-of dates in
  # cfg$season_months.
  asof_dates <- asof_dates[.in_season_date(asof_dates, cfg)]
  if (!length(asof_dates)) stop("No in-season as-of dates to nowcast.")
  sm  <- cfg$season_months
  lab <- .season_label(sort(unique(.season_of_date(asof_dates, cfg))), cfg)
  when <- if (is.null(sm)) sprintf("from %s to %s", .us_date(min(asof_dates)), .us_date(max(asof_dates)))
          else sprintf("in %s through %s of %s", month.name[sm[1]], month.name[sm[2]],
                       if (length(lab) > 2L) paste(lab[1], "to", lab[length(lab)]) else .and_list(lab))
  message(sprintf("Rebuilding past nowcasts on %d as-of dates %s. This can take an hour or more.",
                  length(asof_dates), when))
  rt_full <- .cyc_full_triangle(dt, cfg)     # built once and trimmed to each as-of date
  out <- lapply(asof_dates, function(a) {
    dd <- .cyc_asof_draws(dt, cfg, a, draws_fn, rt_full = rt_full)
    hh <- if (is.null(dd)) NULL else .cyc_extract_horizons(dd, .cyc_reported(rt_full, a), cfg, a)
    made <- !is.null(hh) && nrow(hh) > 0L
    if (made) hh[, `:=`(asof = a, asof_wday = as.integer(format(a, "%w")))]
    # A date with no nowcast is missing from every score, and its status gives the reason.
    # The retrospective nowcast counts are NA when the model call failed.
    r <- .retro_counts(dd)
    status <- data.table(asof = a, season = .season_of_date(a, cfg), nowcast_made = made,
                         n_retro_expected = r[["expected"]], n_retro_used = r[["used"]],
                         reason = if (made) NA_character_
                                  else if (!is.null(dd)) "the model ran but gave no 7-day period to total"
                                  else .why_no_nowcast(dt, cfg, a, draws_fn, rt_full = rt_full))
    list(history = if (made) hh, status = status)
  })
  res <- rbindlist(lapply(out, `[[`, "history"))
  setattr(res, "asof_status", rbindlist(lapply(out, `[[`, "status")))
  res
}

# Warns when any as-of date gave no nowcast. Those dates are missing from every score.
.warn_dropped <- function(fit) {
  d <- fit$dropped_asof
  if (!nrow(d)) return(invisible())
  # Consecutive dates read as one range, matching numbers.
  rng <- .date_runs(d$asof)
  warning(sprintf("%d as-of %s gave no nowcast and %s missing from the scores (%s%s). ",
                  nrow(d), if (nrow(d) == 1L) "date" else "dates", if (nrow(d) == 1L) "is" else "are",
                  paste(head(rng, 5L), collapse = "; "), if (length(rng) > 5L) "; ..." else ""),
          "See fit$dropped_asof for the reasons.", call. = FALSE)
}

# ---- Nowcast status by as-of date -------------------------------------------
# From fit$asof_status (get_cyc_fit()), which covers the in-season as-of dates, for the
# seasons in `years`.
.asof_status <- function(fit, years = NULL) {
  st <- as.data.table(fit$asof_status)
  if (!is.null(years)) st <- st[season %in% years]
  st
}
# One row per season and month, with the as-of dates, those with no nowcast, those whose
# prediction intervals rest on fewer retrospective nowcasts than the settings specify, the
# number specified (retro_specified), and the fewest made (NA in a month with no nowcast).
nowcast_status_table <- function(fit, years = NULL) {
  st <- .asof_status(fit, years)
  out <- st[, .(asof_dates      = .N,
                no_nowcast      = sum(!nowcast_made),
                fewer_retro     = sum(nowcast_made & n_retro_used < n_retro_expected),
                retro_specified = if (any(nowcast_made)) max(n_retro_expected[nowcast_made]) else NA_integer_,
                retro_used_min  = if (any(nowcast_made)) min(n_retro_used[nowcast_made]) else NA_integer_),
            by = .(season, m = data.table::month(asof))]
  setorder(out, season, m)
  out[, month := month.abb[m]][, m := NULL]
  setcolorder(out, c("season", "month"))[]
}
# The as-of dates with no nowcast or with fewer retrospective nowcasts than specified,
# with the reason for each date with no nowcast.
nowcast_status_detail <- function(fit, years = NULL) {
  .asof_status(fit, years)[!(nowcast_made) | n_retro_used < n_retro_expected]
}
# A figure of the retrospective nowcasts used for the prediction intervals on each as-of
# date, with one panel per season. Dates with no nowcast are marked at the baseline, and the
# legend gives the number the settings specify.
plot_nowcast_status <- function(fit, cfg = CFG, years = NULL) {
  st <- .asof_status(fit, years)
  n_alloc <- max(st$n_retro_expected, na.rm = TRUE)
  lv <- c(sprintf("%d, as specified", n_alloc), sprintf("Fewer than %d", n_alloc), "No nowcast")
  st[, status := factor(fifelse(!nowcast_made, lv[3],
                         fifelse(n_retro_used < n_retro_expected, lv[2], lv[1])), levels = lv)]
  st[, season_lab := .season_label(season, cfg)]
  cols <- setNames(c(.BLUE, "#c2a35a", "#b2182b"), lv)
  # The legend lists only the statuses that occur. An unused entry would also make ggplot2
  # warn that a manual scale matches no data.
  bars <- intersect(lv[1:2], as.character(st[(nowcast_made), unique(status)]))
  p <- ggplot(st, aes(asof, n_retro_used)) +
    geom_col(data = st[(nowcast_made)], aes(fill = status), width = 0.8) +
    scale_fill_manual(values = cols, breaks = bars, name = NULL)
  if (any(!st$nowcast_made))
    p <- p + geom_point(data = st[!(nowcast_made)], aes(y = 0, colour = status),
                        shape = 4, size = 1.6, stroke = 0.8) +
      scale_colour_manual(values = cols[3], name = NULL)
  p <- p +
    facet_wrap(~ season_lab, ncol = 1, scales = "free_x") +
    scale_x_date(date_labels = "%b %d") +
    scale_y_continuous(limits = c(0, n_alloc), expand = expansion(mult = c(0.03, 0.05))) +
    labs(x = "As-of date", y = "Retrospective nowcasts used") +
    guides(fill = guide_legend(order = 1), colour = guide_legend(order = 2)) +
    .theme_cyc() + theme(legend.position = "top")
  nf <- st[!(nowcast_made), .N, by = season_lab]
  nf_txt <- if (nrow(nf)) sprintf("A red cross marks each as-of date with no nowcast (%s).",
                                  .and_list(sprintf("%d in %s", nf$N, nf$season_lab)))
            else "Every as-of date has a nowcast."
  # The interpretation sentence appears only when a date has fewer than specified.
  fewer <- st[status == lv[2], .N] > 0L
  yrs <- range(st$season)
  list(plot = p,
       title = sprintf("Retrospective nowcasts used for each day's prediction intervals, %s",
                       if (yrs[1] == yrs[2]) .season_label(yrs[1], cfg)
                       else paste(.season_label(yrs, cfg), collapse = " to ")),
       caption = paste(sprintf(paste(
         "Each bar is one in-season as-of date. baselinenowcast estimates the prediction",
         "intervals from %d retrospective nowcasts. The package leaves out a retrospective",
         "nowcast when no case in its delay window was reported on its %s."), n_alloc, cfg$reference_label),
         if (fewer) sprintf(paste("For as-of dates with fewer than %d retrospective nowcasts (gold bars), the",
                                  "prediction interval width is less certain."), n_alloc),
         nf_txt))
}

# WIS (Bracher et al. 2021) and its parts from scoringutils, one row per value of y.
# Dispersion is the prediction interval width. Over-prediction and under-prediction
# measure how far the eventual total falls below or above the prediction intervals.
# Coverage is computed from the stored bounds at CFG$pi_levels (50% and 80%), since
# scoringutils defaults to 50% and 90%.
# log = TRUE takes log(x + 1) of the eventual total and of each nowcast quantile before
# scoring (scoringutils' log_shift). The score then measures relative error, comparable
# between weeks with few cases and weeks with many.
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
# `years` gives the seasons to score, e.g. CFG$past_years. Daily as-of dates overlap,
# which leaves coverage unbiased but makes it look more precise than it is.
# season_only = TRUE limits the tables to in-season periods.
# `standard` is "provisional" (the default, max_delay days) or "final" (eventual_days_final
# days). Only weeks at least that old are scored. `dropped` is fit$dropped_asof, which
# gives the captions the reason for each as-of date with no nowcast.
validate_cyc <- function(fit_history, cfg, years,
                         levels = .pi_levels(cfg),
                         season_months = cfg$season_months, season_only = FALSE,
                         standard = c("provisional", "final"), dropped = NULL) {
  standard <- match.arg(standard)
  lv <- .pi_levels(list(pi_levels = levels)); p <- .pi_pct(lv)
  have_asof <- unique(as.Date(fit_history$asof))
  d <- as.data.table(copy(fit_history))
  if (standard == "provisional") {
    if (!"eventual_provisional" %in% names(d))
      stop("fit_history has no eventual_provisional column. Rebuild the cache with the current code.")
    d[, eventual := eventual_provisional]
  }
  # A median nowcast of 0 is a prediction and is scored.
  d <- d[is.finite(nowcast) & is.finite(eventual)]
  d <- .add_season(d, list(season_months = season_months))   # mark in-season rows
  d[, epiyear := .season_of(week_ending, list(season_months = season_months))]   # season of each week
  # Score every period in those seasons, including those the display withholds.
  test <- copy(d[epiyear %in% years])
  if (!nrow(test)) stop("No scored nowcasts in years ", paste(years, collapse = ", "), ".")
  test[, `:=`(cover_in  = as.integer(eventual >= lo_in  & eventual <= hi_in),
              cover_out = as.integer(eventual >= lo_out & eventual <= hi_out))]
  sm <- if (is.null(season_months)) NULL else as.integer(season_months)
  # Scores the published quantity, the 7-day total.
  .q <- test[, .SD, .SDcols = patterns("^q[0-9]{3}$")]
  wc <- .wis_scoringutils(test$eventual, .q)
  test[, `:=`(dispersion = wc$dispersion, overprediction = wc$overprediction,
              underprediction = wc$underprediction, wis = wc$wis,
              wis_log = .wis_scoringutils(test$eventual, .q, log = TRUE)$wis)]

  nm_in <- sprintf("cover%d_pct", p[1]); nm_out <- sprintf("cover%d_pct", p[2])

  # ---- Run-day diagnostics at the same-week horizon, in season ---------------
  # Whether the run day changes how complete the week looks and how good the nowcast is.
  # mae is in cases.
  we    <- test[horizon == 0]
  wscope <- if (any(we$in_season)) "in-season" else "all"
  if (wscope == "in-season") we <- we[in_season == TRUE]
  # Labeled by run day (the day after the as-of date). The cache stores the as-of
  # weekday.
  we[, weekday := factor(.DOW7[(asof_wday + 1L) %% 7L + 1L], levels = .DOW7)]
  run_stats <- function(x, by) x[, .(
      n                = .N,
      completeness_pct = 100 * mean(observed / pmax(eventual, 1)),
      wis              = mean(wis),
      mae              = mean(abs(nowcast - eventual))), by = by]
  by_weekday_error <- run_stats(we, "weekday")[order(weekday)]
  by_weekday_error[, scope := wscope]
  # Weekend (Saturday and Sunday) and weekday runs pooled, from the unrounded runs.
  by_weekend_error <- run_stats(we[, group := ifelse(weekday %in% c("Sat", "Sun"), "Weekend", "Weekday")],
                                "group")[order(group == "Weekday")]

  scored <- if (isTRUE(season_only)) test[in_season == TRUE] else test
  if (isTRUE(season_only) && !nrow(scored))
    stop("season_only = TRUE but no scored periods fall inside the season window (season_months).")

  # By horizon, completeness (observed / eventual total) and the cases still to come,
  # actual and predicted. If to_come_nowcast is well below to_come_actual, the delay estimate
  # overstates completeness. n_withheld counts periods the display would withhold,
  # which are still scored.
  .mo <- .cyc_min_count(cfg)
  scored[, .withheld := .cyc_withheld(observed, horizon, cfg)]   # as in the display
  by_horizon <- scored[, .(n = .N,
                           ci = 100 * mean(cover_in),
                           co = 100 * mean(cover_out),
                           completeness_pct = 100 * mean(observed / pmax(eventual, 1)),
                           to_come_actual = mean(eventual - observed),
                           to_come_nowcast   = mean(pmax(nowcast - observed, 0)),
                           n_withheld = sum(.withheld)),
                       by = horizon][order(horizon)]

  # The same coverage for each season. Pooling can hide a season that differs from the
  # rest.
  by_year_horizon <- scored[, .(n = .N,
                                ci = 100 * mean(cover_in),
                                co = 100 * mean(cover_out)),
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
    # me_nowcast is signed (above 0, the nowcast was too high), and errors in opposite
    # directions cancel.
    by_reported_band <- h0[, .(
        n              = .N,
        withheld       = edges[as.integer(band[1])] < .mo,
        mae_nowcast    = mean(abs(nowcast - eventual)),
        mae_reported   = mean(abs(observed - eventual)),
        me_nowcast     = mean(nowcast - eventual)),
      by = band][order(band)]
  }
  # The tables are left unrounded, and each figure, table, or print rounds once (.rounded()).
  # Coverage columns are named for the configured levels (e.g. cover80_pct).
  for (t in list(by_horizon, by_year_horizon))
    if (nrow(t)) setnames(t, c("ci", "co"), c(nm_in, nm_out))

  wis <- scored[, .(n = .N,
                    wis             = mean(wis),
                    dispersion      = mean(dispersion),
                    overprediction  = mean(overprediction),
                    underprediction = mean(underprediction)),
                by = horizon][order(horizon)]
  # The reference dates and as-of dates scored, for figure captions.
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
       by_weekday_error = by_weekday_error, by_weekend_error = by_weekend_error,
       wis         = wis,
       eval_period = eval_period,
       levels      = lv,
       seasons     = list(season_months = sm),     # for season names in figures
       reference_label = cfg$reference_label,      # for figure text
       dropped_asof = dropped,                     # for the season review's caption
       standard    = list(type = standard, days = if (standard == "final") cfg$eventual_days_final
                                              else cfg$max_delay),
       scope_text  = if (isTRUE(season_only) && !is.null(sm))
                       .scope_sentence(years, .asof_gaps(have_asof, years, sm, dropped),
                                       min(have_asof), cfg, sm,
                                       if (standard == "final") cfg$eventual_days_final else cfg$max_delay))
}

# Caption sentence on what was scored. Without an in-season scope it gives the range of
# reference dates. The windows overlap, which would make a count of weeks misleading.
.eval_scope <- function(val) {
  if (!is.null(val$scope_text)) return(val$scope_text)
  ep <- val$eval_period
  if (is.null(ep)) return("")
  sprintf("Cases with %s from %s%s%s.",
          .a_ref(val),
          .us_range(ep$diag_from, ep$diag_to),
          if (isTRUE(ep$season_only)) ", in season" else "",
          if (!is.null(val$standard$days))
            sprintf(", compared with eventual totals that include cases reported within %d days of the %s", val$standard$days,
                    val$reference_label) else "")
}


# Lower edges of the reported-count bands, every 5 cases, with the minimum count `mo`
# always an edge. Used by validate_cyc() and summary_numbers().
.band_edges <- function(mo) sort(unique(c(seq(0L, 20L, by = 5L), if (mo > 0L) mo)))

# Rounds the decimal columns of a table for printing. The tables from validate_cyc()
# are unrounded, so each display rounds only once.
.rounded <- function(x, digits = 2) {
  x <- data.table::copy(data.table::as.data.table(x))
  for (j in names(x)) if (is.double(x[[j]])) data.table::set(x, j = j, value = round(x[[j]], digits))
  x
}

# ---- Run-day table ----------------------------------------------------------
# validate_cyc()$by_weekday_error, one row per run day, followed by the weekend
# (Saturday and Sunday) and weekday rows of by_weekend_error.
run_day_table <- function(val) {
  bw <- as.data.table(val$by_weekday_error)
  if (!nrow(bw)) return(data.table())
  ge <- as.data.table(val$by_weekend_error)
  rbind(bw[, .(run_day = as.character(weekday), n, completeness_pct, wis, mae)],
        ge[, .(run_day = group, n, completeness_pct, wis, mae)])
}

# ---- Reported-band table ----------------------------------------------------
# validate_cyc()$by_reported_band formatted for the report. One row per measure and one
# column per band of cases reported by the as-of date.
reported_band_table <- function(val) {
  b <- as.data.table(val$by_reported_band)
  if (!nrow(b)) return(data.frame())
  rows <- list(
    "Same-week nowcasts (n)"               = as.character(b$n),
    "Withheld by the display"              = ifelse(b$withheld, "Yes", "No"),
    "Mean absolute error, nowcast (cases)" = sprintf("%.1f", b$mae_nowcast),
    "Mean absolute error, reported count (cases)" = sprintf("%.1f", b$mae_reported),
    "Closer to the eventual total"         = ifelse(b$mae_nowcast < b$mae_reported, "nowcast",
                                             ifelse(b$mae_nowcast > b$mae_reported, "reported", "tie")),
    "Mean error, nowcast (cases, above 0 is too high)" = sprintf("%+.1f", b$me_nowcast))
  # Padding the labels to one width left-aligns them when printed.
  out <- data.frame(format(names(rows)), do.call(rbind, rows), row.names = NULL,
                    check.names = FALSE, stringsAsFactors = FALSE)
  names(out) <- c("Cases reported by the as-of date", as.character(b$band))
  out
}

# ---- Coverage figure --------------------------------------------------------
# Coverage by horizon against the targets (dashed), pooled (thick) and for each season
# (thin, when val spans more than one). Above target means the prediction intervals are
# wider than needed, and below means they are too narrow.
# The seasons `val` scored, for figure titles, as "2023–2025 seasons" or "2026 season".
.val_seasons <- function(val) .seasons_label(val$scores$epiyear, val$seasons)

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
  ymax <- min(110, ceiling((max(c(long$coverage, yl$coverage, pc)) + 10) / 5) * 5)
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
    geom_text(data = nom, aes(x = max(long$horizon), y = y, label = "target"), colour = "black",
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
    # Ticks every 10% wherever the data fall, and headroom above the highest point or
    # target for its percentage label.
    scale_y_continuous(breaks = sort(unique(c(pc, seq(0, 100, 10)))),
                       limits = c(min(pc[1] - 5, floor(ymin / 5) * 5), ymax)) +
    labs(x = "Horizon (days before the as-of date)",
         y = "Coverage (%)") +
    .theme_cyc() +
    # One-row legend above the panels, at the right, as in the season review.
    theme(panel.grid.minor = element_blank(), panel.spacing.x = unit(1.5, "lines"),
          legend.position = "top", legend.justification = "right",
          legend.direction = "horizontal", legend.margin = margin(0, 0, 0, 0),
          legend.key.width = unit(1.1, "cm"))   # long enough to show each line type
  title <- paste0("Prediction interval coverage by horizon, ", .val_seasons(val))
  # `body` is the caption without the evaluation period, for the combined figure.
  body <- paste0(sprintf("Percentage of 7-day periods whose eventual total fell inside the %d%% and %d%% ", pc[1], pc[2]),
                 "prediction intervals",
                 if (!is.null(yl)) ", for all seasons pooled (thick solid line) and each season (see legend)," else "",
                 " against the targets (dashed).",
                 if (n_missing) " Only horizons with an estimable prediction interval are shown.")
  list(plot = p, title = title, caption = paste(body, .eval_scope(val)), body = body)
}

# ---- WIS figure -------------------------------------------------------------
# The WIS decomposition by horizon (stacked bars, lower is better).
plot_wis_validation <- function(val) {   # named apart from scoringutils' plot_wis()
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
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +   # room for the label above the tallest bar
    labs(x = "Horizon (days before the as-of date)",
         y = "Mean WIS") +
    .theme_cyc() +
    theme(panel.grid.minor = element_blank(), legend.direction = "vertical",
          legend.justification = c(1, 1), legend.background = element_blank(),
          legend.position = "inside", legend.position.inside = c(0.98, 0.98))
  title <- paste0("Weighted interval score (WIS) decomposition by horizon, ", .val_seasons(val))
  body  <- paste("Mean WIS (lower is better, given above each bar), split into prediction interval",
                 "width (dispersion), over-prediction, and under-prediction.")
  list(plot = p, title = title, caption = paste(body, .eval_scope(val)), body = body)
}

# ---- Coverage and WIS figure ------------------------------------------------
# Coverage (A) above the WIS decomposition (B), as one figure.
plot_coverage_wis <- function(val) {
  a <- plot_validation(val); b <- plot_wis_validation(val)
  # Panel letters as in the season review, such as "A."
  p <- a$plot / b$plot + patchwork::plot_annotation(tag_levels = "A", tag_suffix = ".") &
    theme(plot.tag = element_text(size = rel(1)))
  title <- paste0("Prediction interval coverage (A) and weighted interval score (WIS) decomposition (B) by horizon, ",
                  .val_seasons(val))
  caption <- paste("(A)", a$body, "(B)", b$body, .eval_scope(val))
  list(plot = p, title = title, caption = caption)
}

# ---- Run-day figure ---------------------------------------------------------
# WIS, MAE, and completeness at run time by run day (in season, same-week horizon). Look
# for a smooth pattern across days. Each day's sample is small and overlaps the others,
# which makes the single best day partly luck.
plot_weekday_diagnostics <- function(val) {
  bw <- as.data.table(val$by_weekday_error)
  if (!nrow(bw)) { message("No same-week nowcasts to show by run day."); return(invisible(NULL)) }
  # The two error measures first, then the completeness that might explain them.
  labs4 <- c(wis              = "Mean weighted interval score (lower is better)",
             mae              = "Mean absolute error in cases (lower is better)",
             completeness_pct = "Reported at run time (% of eventual total)")
  long <- data.table::melt(bw, id.vars = "weekday",
                           measure.vars = names(labs4),
                           variable.name = "metric", value.name = "value")
  long[, metric := factor(labs4[as.character(metric)], levels = unname(labs4))]
  p <- ggplot(long, aes(weekday, value)) +
    geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
    geom_col(fill = .BLUE, width = 0.68) +
    # One column with a shared run-day axis, to read each day down the three measures.
    facet_wrap(~ metric, ncol = 1, scales = "free_y") +
    labs(x = "Run day (reports included through the previous day)", y = NULL) +
    .theme_cyc() +
    theme(panel.grid.minor = element_blank())
  n_runs <- if (length(unique(bw$n)) == 1L) as.character(bw$n[1]) else
              sprintf("%d to %d", min(bw$n), max(bw$n))
  title <- paste0("Nowcast quality by run day, ", .val_seasons(val))
  caption <- paste0("Same-week horizon.",
                    if (bw$scope[1] == "all") " All weeks, in and out of season." else "",
                    " Each bar averages the ", n_runs, " runs made on that weekday. Nowcasts made on consecutive days cover overlapping 7-day ",
                    "periods, which makes neighboring bars related. ",
                    .eval_scope(val))
  list(plot = p, title = title, caption = caption)
}

# ---- Summarize baselinenowcast's messages during a rebuild -------------------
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
  message("\nMessages from baselinenowcast during the rebuild, with numbers replaced by {n}. ",
          "num_min and num_max give the range of the replaced numbers.")
  print(tab[, .(n, num_min = round(num_min, 3), num_max = round(num_max, 3),
                message = substr(message, 1, 96))])
}

# The functions that build the cached history. Changing any of them forces a rebuild,
# as a settings change does. Their code is hashed without comments, and only code
# changes count.
.HISTORY_FNS <- c(".cyc_extract_horizons", ".cyc_asof_draws", ".with_seed", ".bnc_daily_draws",
                  ".cyc_horizon_history", ".cyc_eventual", ".cyc_horizons",
                  ".cyc_full_triangle", ".cyc_snapshot", ".cyc_reported",
                  ".trim_to_recent", ".hist_rows", ".model_triangle", ".first_full_asof", ".record_start",
                  ".record_end", ".reports_end",
                  ".in_season_date", ".add_season", ".retro_counts")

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
    "This session is out of date. The history-building functions loaded in this session do not ",
    "match ", paste(path, collapse = " and "), ". You are about to rebuild with code ",
    "that is not what the files say. Restart R and run the files again. Re-running ",
    "the files in this session will not remove functions that were deleted from the files.")
  invisible(TRUE)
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
              eventual_days_final = as.integer(cfg$eventual_days_final),
              record_start = .record_start(cfg, min(dt$reference_date)),
              record_end = .record_end(cfg, max(dt$report_date)),
              reports_through = .reports_end(cfg, max(dt$report_date)))
  if (!rebuild && file.exists(cache_file)) {
    cached  <- readRDS(cache_file)
    changed <- names(key)[!vapply(names(key), function(k)
                 isTRUE(all.equal(cached[[k]], key[[k]], check.attributes = FALSE)), logical(1))]
    if (!length(changed)) {
      message("Using cached past nowcasts (", cache_file, ").")
      .warn_dropped(cached)
      return(cached)
    }
    show <- function(x) if (is.null(x)) "none" else paste(x, collapse = "/")
    why  <- vapply(changed, function(k) switch(k,
              data_fingerprint = "the data changed",
              code_fingerprint = "the code that builds them changed",
              bnc_version      = sprintf("baselinenowcast changed from %s to %s",
                                         show(cached[[k]]), show(key[[k]])),
              sprintf("%s changed from %s to %s", k, show(cached[[k]]), show(key[[k]]))), character(1))
    message("Rebuilding the past nowcasts, which takes an hour or more, because ",
            .and_list(why), ".")
  }
  .warn_if_stale_session()
  .mt   <- .tally_messages(.cyc_horizon_history(dt, cfg, draws_fn))
  hist  <- .mt$value
  asof_status <- attr(hist, "asof_status")
  dropped <- asof_status[!(nowcast_made), .(asof, reason)]
  .print_msg_tally(.mt$tally)
  message(asof_status[nowcast_made & n_retro_used < n_retro_expected, .N], " as-of dates have ",
          "prediction intervals based on fewer retrospective nowcasts than the settings specify (see ",
          "nowcast_status_table()).")
  # Both eventual totals. Weeks old enough for the provisional total (max_delay days) are
  # kept, and `eventual` (the final eventual total) stays NA until the week is eventual_days_final
  # days old.
  tr_rt <- setnames(.cyc_eventual(dt, cfg, cfg$max_delay), "eventual", "eventual_provisional")
  hist  <- merge(hist, tr_rt, by = "week_ending")
  hist  <- merge(hist, .cyc_eventual(dt, cfg, cfg$eventual_days_final), by = "week_ending", all.x = TRUE)
  hist  <- .add_season(hist, cfg)                 # mark in-season rows
  fit   <- c(list(history = hist, dropped_asof = dropped, asof_status = asof_status,
                  horizons = .cyc_horizons(cfg), season_months = cfg$season_months),
             key)
  saveRDS(fit, cache_file)
  .warn_dropped(fit)
  fit
}

# ===========================================================================
# SEASON REVIEW (after the season). One season against the others, week by week, for
# cases, reporting delay, and nowcast accuracy and error, on the 7-day periods the seasonal
# figure uses. Then each nowcast's error, split into sources such as late reports and
# changes in reporting delays.
#
# Reporting measures for the 7-day periods ending on `weekday`, at the `days` standard.
# Counts cases reported within `days` of the reference date. A period must lie inside the
# record, have `days` of reports after its last day, and end in season, the rule the scores
# use. year is the season and week the week within it (.season_week()). A period with no
# cases has cases = 0 and NA for the other measures. Mean delay is averaged over cases.
# pct_late is the percentage reported after cfg$max_delay days.
.period_reporting <- function(dt, cfg, days, weekday = cfg$review_weekday) {
  ends <- seq(.record_start(cfg, min(dt$reference_date)) + 6L, .record_end(cfg, max(dt$report_date)), by = "day")
  ends <- ends[as.integer(format(ends, "%w")) == weekday & .in_season_date(ends, cfg) &
               ends + days <= .reports_end(cfg, max(dt$report_date))]
  x <- dt[report_date >= reference_date][, delay := as.integer(report_date - reference_date)]
  x <- x[delay <= days]
  x[, week_ending := reference_date + ((weekday - as.integer(format(reference_date, "%w"))) %% 7L)]
  w <- x[week_ending %in% ends,
         .(cases = as.numeric(sum(count)), mean_delay = sum(delay * count) / sum(count),
           pct_7 = 100 * sum(count[delay <= 7]) / sum(count),
           pct_late = 100 * sum(count[delay > cfg$max_delay]) / sum(count)),
         by = week_ending][data.table(week_ending = ends), on = "week_ending"]
  w[is.na(cases), cases := 0]
  w[, `:=`(year = .season_of_date(week_ending, cfg), week = .season_week(week_ending, cfg))][]
}

# `val` is validate_cyc() over every season to show, with standard = "final", which puts
# cases, delays, and scores on one standard. Each point in panels A to F is one 7-day
# period ending on `weekday`, and each scored point is one nowcast, at the end of the
# period it covers. Every nowcast shown was made as of that weekday, since horizons are
# whole weeks.
plot_season_review <- function(dt, val, cfg, focus_year = cfg$current_year,
                               horizons = c(0L, 7L), weekday = cfg$review_weekday) {
  days <- val$standard$days
  if (is.null(days) || !identical(val$standard$type, "final"))
    stop("val must be scored with standard = \"final\" (", cfg$eventual_days_final,
         " days), which gives cases, delays, and scores one standard.")
  wr  <- .period_reporting(as.data.table(dt), cfg, days, weekday)
  sc  <- as.data.table(val$scores)[horizon %in% horizons & as.integer(format(week_ending, "%w")) == weekday]
  ws  <- sc[, .(year = .season_of_date(week_ending, cfg), week = .season_week(week_ending, cfg),
                week_ending, horizon, wis_log)]
  hz <- function(h) sub("^S", "s", .horizon_label(h))
  m_lab <- c(cases = sprintf("Weekly cases (within %d days)", days),
             mean_delay = "Mean reporting delay (days)",
             pct_7 = "% reported within 7 days",
             pct_late = sprintf("%% reported on days %d–%d", cfg$max_delay + 1L, days),
             setNames(paste0("Log WIS, ", hz(horizons)), paste0("wis_", horizons)))
  # Panel letters in reading order, left to right and then top to bottom.
  m_lab <- setNames(paste0(LETTERS[seq_along(m_lab)], ". ", m_lab), names(m_lab))
  long <- rbind(
    melt(wr, id.vars = c("year", "week", "week_ending"), variable.name = "measure", value.name = "value"),
    ws[, .(year, week, week_ending, measure = paste0("wis_", horizon), value = wis_log)])
  long <- long[year %in% unique(c(cfg$past_years, focus_year)) & !is.na(value)]
  long[, measure := factor(m_lab[as.character(measure)], levels = m_lab)]
  # As in the seasonal figure, the focus season is on real dates, with earlier seasons placed
  # by week and ticks counted from the as-of date when it is one of the focus season's
  # period ends.
  first  <- .season_dates(focus_year, cfg)[1]
  anchor <- first + ((weekday - as.integer(format(first, "%w"))) %% 7L)
  if (!is.null(cfg$asof) && as.integer(format(as.Date(cfg$asof), "%w")) == weekday &&
      .season_of_date(as.Date(cfg$asof), cfg) == focus_year) anchor <- as.Date(cfg$asof)
  long[, x := fifelse(year == focus_year, week_ending, anchor + 7L * (week - .season_week(anchor, cfg)))]
  long[, year := factor(year)]
  foc <- long[year == focus_year]; oth <- long[year != focus_year]
  # Earlier seasons in their fixed colors and the focus season in blue, in one legend
  # ordered as in the nowcast figure, with the focus season first and then earlier seasons,
  # newest first.
  prev  <- setdiff(levels(long$year), as.character(focus_year))
  yrs   <- c(as.character(focus_year), rev(prev))
  pal   <- c(.year_colors(prev, cfg$current_year - 1L), setNames(.BLUE, as.character(focus_year)))
  lty   <- c(.year_linetypes(prev, cfg$current_year - 1L), setNames("solid", as.character(focus_year)))
  lw    <- ifelse(names(pal) == as.character(focus_year), 1.1, 0.6)
  # The % reported within 7 days panel runs from 0 to 100, and both WIS panels share a
  # range from 0, which lets the horizons compare directly.
  w_lab <- m_lab[paste0("wis_", horizons)]
  span <- rbind(
    data.table(measure = m_lab[["pct_7"]], value = c(0, 100)),
    data.table(measure = rep(w_lab, each = 2), value = c(0, max(0.5, long[measure %in% w_lab, value]))))
  span[, `:=`(measure = factor(measure, levels = m_lab), x = min(long$x))]
  # Whole-number ticks except on the small-valued WIS panels.
  brk <- function(lim) { b <- pretty(lim); if (diff(lim) < 3) return(b)
                         b <- b[b == round(b)]; if (length(b) >= 2) b else seq(ceiling(lim[1]), floor(lim[2])) }
  # Seasons are named "2023–2025" when within a year, otherwise "2022–23 to 2024–25".
  foc_lab  <- .season_label(focus_year, cfg)
  pr       <- range(as.integer(prev))
  prev_lab <- if (identical(.season_label(pr[1], cfg), as.character(pr[1]))) paste(pr, collapse = "–")
              else paste(.season_label(pr, cfg), collapse = " to ")
  sm <- cfg$season_months
  title <- sprintf("Weekly cases, reporting delay, and nowcast accuracy, %s compared with %s",
                   if (is.null(sm)) foc_lab else paste(foc_lab, "season"),
                   if (is.null(sm)) prev_lab else paste("the", prev_lab, "seasons"))
  # "same-week, 0-day" and "1-week-prior, 7-day", which sit inside the caption's parentheses.
  ha <- sub(" \\((.*)\\)", ", \\1", .horizon_adj(horizons))
  # As-of dates in the focus season with no nowcast.
  miss <- as.data.table(val$dropped_asof)
  miss <- if (nrow(miss)) miss[.season_of_date(asof, cfg) == focus_year, asof]
  caption <- paste(
    sprintf(paste("Each point is one 7-day period ending on a %s, for %s (thick solid line) and earlier",
                  "seasons (see legend). Earlier seasons' 7-day periods are aligned by MMWR week."),
            .weekday_name(weekday), foc_lab),
    sprintf(paste("Panel A shows the final eventual total (cases reported within %d days of the %s).",
                  "Panels E and F score the nowcasts",
                  "from weekly %s runs, which use reports through %s. Each period is scored from the run %s",
                  "(%s horizon, left) and the run %d days later (%s horizon, right)."),
            days, cfg$reference_label, .weekday_name((weekday + 1L) %% 7L), .weekday_name(weekday),
            if (horizons[1] == 0L) "the day after the period ends" else sprintf("%d days after the period ends", horizons[1] + 1L),
            ha[1], horizons[2] - horizons[1], ha[2]),
    "Log WIS is the weighted interval score after taking log(x + 1) of both the final eventual total and",
    "the nowcast's quantiles, which measures relative error (Bosse et al. 2023). Lower is better.",
    if (length(miss)) sprintf("No nowcast could be made as of %s.", .and_list(.date_runs(miss))))

  xr  <- range(long$x)
  tk  <- function(by) anchor + by * seq(ceiling(as.numeric(xr[1] - anchor) / by), floor(as.numeric(xr[2] - anchor) / by))
  maj <- tk(28L)   # labeled every 4 weeks with weekly minor ticks, as in the seasonal figure
  p <- ggplot(foc, aes(x, value, colour = year, linetype = year)) +
    geom_blank(data = span, inherit.aes = FALSE, aes(x, value)) +
    geom_line(data = oth, aes(group = year), linewidth = 0.6) +
    geom_line(linewidth = 1.1) +
    geom_point(size = 1.5) +
    # Titles over 28 characters take two lines, which fits a 6.5-inch plot pane at
    # fig_font_size.
    facet_wrap(~ measure, ncol = 2, scales = "free_y",
               labeller = as_labeller(function(x) .wrap_title(x, width = 28))) +
    scale_colour_manual(values = pal, breaks = yrs, labels = .season_label(yrs, cfg), name = NULL,
                        guide = guide_legend(override.aes = list(linewidth = lw[match(yrs, names(pal))]))) +
    scale_linetype_manual(values = lty, breaks = yrs, labels = .season_label(yrs, cfg), name = NULL) +
    scale_y_continuous(breaks = brk) +
    scale_x_date(breaks = maj, minor_breaks = tk(7L),
                 labels = paste(month.abb[as.integer(format(maj, "%m"))], format(maj, "%d")),
                 guide = .minor_ticks_guide(), expand = expansion(mult = c(0.02, 0.02))) +
    labs(x = sprintf("Week-ending date, %s", foc_lab), y = NULL) +
    .theme_cyc() +
    # One-row legend above the panels at the right, and panel titles on white.
    theme(legend.position = "top", legend.justification = "right",
          legend.direction = "horizontal", legend.margin = margin(0, 0, 0, 0),
          legend.background = element_blank(), legend.key = element_blank(),
          legend.key.width = unit(1.1, "cm"),   # long enough to show each line type
          plot.margin = margin(5.5, 12, 5.5, 5.5),   # room for the legend's last label
          strip.background = element_blank(),
          strip.text = element_text(hjust = 0),
          axis.text.x = element_text(angle = 45, hjust = 1),
          panel.grid.minor = element_blank())
  list(plot = p, title = title, caption = caption,
       data = dcast(long, year + week + week_ending ~ measure, value.var = "value"))
}

# Post-season flipbook of the nowcast as of one day each week across a whole season,
# against the final eventual totals (cfg$eventual_days_final), which were known only
# after the season. Each frame uses only the reports received by its as-of date. Frames
# fall on `weekday` (0 = Sunday), by default cfg$review_weekday. The x-axis spans
# the frames and the weeks before them that the first frame nowcasts, which lets every
# frame show its full nowcast. The static grid shows `n_grid` evenly spaced frames, and
# the GIF shows them all. Writes files only when asked.
make_postseason_flipbook <- function(dt, cfg, year = cfg$current_year, n_grid = 6L,
                                     weekday = cfg$review_weekday,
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
    message("No post-season flipbook for ", .season_label(year, cfg), ", since fewer than two weeks have a final ",
            "eventual total (reports through ", .us_date(.reports_end(cfg, max(dt$report_date))), ").")
    return(invisible(NULL))
  }
  # Each frame nowcasts length(horizons) weeks, and the axis starts that many weeks, less
  # one, before the first frame.
  lead <- length(.cyc_horizons(cfg)) - 1L
  xlim <- c(min(ends) - 7L * lead, max(ends))
  frames <- lapply(ends, function(a)
    as.data.table(cyc_weekly_bins(dt, cfg, asof = a, n_bins = as.integer(a - xlim[1]) %/% 7L + 1L,
                                   draws_fn = draws_fn, note_withheld = FALSE))[week_ending >= xlim[1]])
  # The animation starts at the first frame that shows a same-week nowcast. Earlier frames
  # show only reported counts.
  shown <- vapply(seq_along(ends), function(i)
    isTRUE(frames[[i]][week_ending == ends[i] & horizon == 0L, nowcast_ok]), logical(1))
  if (sum(cumsum(shown) > 0L) < 2L) {
    message("No post-season flipbook for ", .season_label(year, cfg), ", since fewer than two weeks show a ",
            "same-week nowcast.")
    return(invisible(NULL))
  }
  keep <- cumsum(shown) > 0L
  ends <- ends[keep]
  xlim[1] <- min(ends) - 7L * lead
  frames <- lapply(frames[keep], function(b) b[week_ending >= xlim[1]])
  eventual <- ev_all[week_ending %in% seq(xlim[1], xlim[2], by = 7L)]
  ymax <- max(eventual$eventual, unlist(lapply(frames, function(b) b[type == "nowcast", hi_out])), na.rm = TRUE)
  ylim <- c(0, ymax * 1.05)
  nc_lab <- .fb_nc_lab(cfg)
  eve_lab <- .fb_eve_lab(cfg, days)
  plots <- Map(function(a, b) .cyc_flipbook_frame_plot(a, b, eventual, xlim, ylim, nc_lab, cfg, eve_lab), ends, frames)

  pick <- unique(round(seq(1L, length(ends), length.out = min(n_grid, length(ends)))))
  grid <- .cyc_flipbook_grid_plot(ends[pick], frames[pick], eventual, xlim, ylim, nc_lab, eve_lab)

  if (isTRUE(save_gif)  && is.null(gif_file))  gif_file  <- sprintf("flipbook_postseason_%d.gif", year)
  if (isTRUE(save_grid) && is.null(grid_file)) grid_file <- sprintf("flipbook_postseason_grid_%d.png", year)
  .write_flipbook(plots, grid, gif_file, grid_file, fps, cfg, Inf, what = "post-season flipbook")
  title <- sprintf("Weekly nowcasts across the %s season compared with the final eventual totals",
                   .season_label(year, cfg))
  # The animation shows every weekly nowcast, and the static grid shows `pick` of them.
  runs <- sprintf("weekly nowcasts as of each %s from %s to %s", .weekday_name(weekday),
                  .us_date(min(ends)), .us_date(max(ends)))
  vs   <- sprintf(", compared with the %ss.", eve_lab)
  first <- if (length(pick) < length(ends))
    sprintf("%s of the %d %s, spaced about evenly", .cap1(.num_word(length(pick))), length(ends), runs)
  else paste("The", runs)
  caption       <- paste(paste0(first, vs), .fb_key_sentence(cfg, days, eve_lab, unit = "panel"))
  video_caption <- paste(paste0("Animated flipbook of ", runs, vs),
                         .fb_key_sentence(cfg, days, eve_lab, unit = "frame"))
  invisible(list(plot = grid, title = title, caption = caption, video_caption = video_caption,
                 plots = plots, asof_dates = ends, eventual = eventual, xlim = xlim, ylim = ylim))
}

# Splits each scored nowcast's error into parts, for 7-day periods ending on `weekday` in
# the `year` season. `val` is validate_cyc() with standard = "final". Each run's delay
# estimate and point nowcast are refit with the package's estimate_delay() and
# apply_delay(), using only the reports available at run time. With seen the cases
# reported so far and F the proportion the delay estimate expects reported for each
# diagnosis date,
#   delay_part = sum(seen / F) - eventual (reports within max_delay days)
#   added      = point nowcast - sum(seen / F)
#   draws      = scored nowcast (median of the draws) - point nowcast
#   late       = final (reports within eventual_days_final days) - eventual
#   error      = nowcast - final = delay_part + added + draws - late
error_parts <- function(dt, val, cfg, year = cfg$current_year, horizons = c(0L, 7L),
                        weekday = cfg$review_weekday) {
  if (!identical(val$standard$type, "final"))
    stop("val must be scored with standard = \"final\" (", cfg$eventual_days_final,
         " days), which supplies the late reports.")
  dt   <- as.data.table(dt)
  md   <- as.integer(cfg$max_delay); days <- as.integer(val$standard$days)
  x <- dt[report_date >= reference_date][, delay := as.integer(report_date - reference_date)][delay <= days]
  x[, period := reference_date + ((weekday - as.integer(format(reference_date, "%w"))) %% 7L)]
  sc <- as.data.table(val$scores)[horizon %in% horizons & !is.na(nowcast) &
                                    as.integer(format(week_ending, "%w")) == weekday &
                                    .season_of_date(week_ending, cfg) == year,
                                  .(period = week_ending, horizon = as.integer(horizon), nowcast)]
  if (!nrow(sc)) stop("val has no scored nowcasts for periods ending on weekday ", weekday,
                      " in the ", .season_label(year, cfg), " season.")
  sc[, asof := period + horizon]
  tot <- x[period %in% sc$period, .(eventual = sum(count[delay <= md]), final = sum(count)), by = period]
  rt <- .cyc_full_triangle(dt, cfg)
  fit_one <- function(a) {
    snap <- .model_triangle(rt, a, cfg)
    if (is.null(snap) || !nrow(snap)) return(NULL)
    n_d <- suppressMessages(allocate_reference_times(snap, scale_factor = cfg$scale_factor,
                              prop_delay = cfg$prop_delay, validate = FALSE))$n_history_delay
    pmf <- tryCatch(as.numeric(suppressMessages(estimate_delay(snap, n = n_d, validate = FALSE))),
                    error = function(e) NULL)
    if (is.null(pmf)) return(NULL)
    pt <- unclass(suppressMessages(apply_delay(snap, pmf, validate = FALSE)))
    list(cdf = cumsum(pmf),
         d = data.table(reference_date = as.Date(rownames(snap)), seen = rowSums(unclass(snap), na.rm = TRUE),
                        point = rowSums(pt, na.rm = TRUE)))
  }
  asofs <- sort(unique(sc$asof))
  fits <- setNames(lapply(asofs, fit_one), as.character(asofs))
  res <- rbindlist(lapply(seq_len(nrow(sc)), function(i) {
    p <- sc$period[i]; a <- sc$asof[i]; f <- fits[[as.character(a)]]
    if (is.null(f)) return(NULL)
    s <- f$d[reference_date > p - 7L & reference_date <= p]
    k <- pmin(as.integer(a - s$reference_date), md) + 1L   # dates past max_delay are fully reported
    data.table(period = p, horizon = sc$horizon[i], seen = sum(s$seen), nowcast = sc$nowcast[i], point = sum(s$point),
               scaled = sum(fifelse(s$seen == 0, 0, s$seen / f$cdf[k])))
  }))
  if (!nrow(res)) stop("No delay estimate could be fitted for any scored nowcast.")
  res <- tot[res, on = "period"]
  res[is.na(eventual), `:=`(eventual = 0L, final = 0L)]   # a period with no cases
  res[, `:=`(delay_part = scaled - eventual, added = point - scaled, draws = nowcast - point,
             late = final - eventual, error = nowcast - final,
             actual_pct = 100 * seen / eventual, delay_pct = 100 * seen / scaled)]
  setorder(res, horizon, period)
  setcolorder(res, c("period", "horizon"))
  setattr(res, "days", c(max_delay = md, final = days))
  setattr(res, "year", as.integer(year)); setattr(res, "weekday", as.integer(weekday))
  res[]
}

# Opening sentences for the error-parts figure. `lead` names the mark, then come the weekly
# runs and the run each panel shows.
.parts_runs <- function(parts, lead) {
  wd <- attr(parts, "weekday"); hz <- sort(unique(parts$horizon))
  when <- if (0L %in% hz) ifelse(hz == 0L, "the day after the period ends", sprintf("%d days later", hz))
          else sprintf("%d days after the period ends", hz + 1L)
  who <- c(paste("Panel", LETTERS[1], "shows"), paste("panel", LETTERS[seq_along(hz)][-1]))
  pan <- sprintf("%s the run %s (%s)", who, when, sub(" [(].*", "", .horizon_adj(hz)))
  paste(sprintf("%s, for nowcasts from weekly %s runs, which use reports through %s.", lead,
                .weekday_name((wd + 1L) %% 7L), .weekday_name(wd)),
        paste0(.and_list(pan), "."))
}

# Period labels and one panel per horizon, for the error-parts figure.
.parts_panels <- function(parts) {
  cur <- copy(parts)
  md_lab <- function(d) sprintf("%s %d", month.abb[as.integer(format(d, "%m"))], as.integer(format(d, "%d")))
  cur[, per := factor(md_lab(period), levels = md_lab(sort(unique(period))))]
  hz <- sort(unique(cur$horizon))
  lab <- paste0(LETTERS[seq_along(hz)], ". ", .horizon_label(hz))
  cur[, panel := factor(lab[match(horizon, hz)], levels = lab)][]
}

# Stacked bars of the parts from error_parts(), one panel per horizon, with the total
# error as a diamond. The parts differ in lightness (dark blue, white, gray, light orange)
# and each has a black outline, which keeps them distinct in black and white.
# Names and fills of the four parts, shared by the error-parts figure and its schematic.
.parts_fills <- function(md, days)
  setNames(c("#1f4e79", "white", "#8c8c8c", "#f9cfa5"),
           c("Cases scaled up by the delay estimate, minus the eventual total", "Amount the method adds",
             "Median minus the point estimate", sprintf("Reports on days %d–%d", md + 1L, days)))

plot_error_parts <- function(parts, cfg) {
  d <- attr(parts, "days"); md <- d[["max_delay"]]; days <- d[["final"]]
  cur <- .parts_panels(parts); year <- attr(parts, "year")
  fills <- .parts_fills(md, days); lv <- names(fills)
  l <- rbind(cur[, .(per, panel, k = 1L, cases = delay_part)], cur[, .(per, panel, k = 2L, cases = added)],
             cur[, .(per, panel, k = 3L, cases = draws)],      cur[, .(per, panel, k = 4L, cases = -late)])
  # Stacks positive parts upward and negative parts downward, in the order of lv.
  setorder(l, panel, per, k)
  l[, end := fifelse(cases >= 0, cumsum(pmax(cases, 0)), -cumsum(pmax(-cases, 0))), by = .(panel, per)]
  l[, `:=`(x = as.integer(per), ymin = pmin(end - cases, end), ymax = pmax(end - cases, end),
           part = factor(lv[k], levels = lv))]
  err_lab <- "Total error, the sum of the parts"
  p <- ggplot(l) +
    geom_rect(aes(xmin = x - 0.4, xmax = x + 0.4, ymin = ymin, ymax = ymax, fill = part),
              colour = "black", linewidth = 0.25) +
    geom_hline(yintercept = 0, colour = "grey30", linewidth = 0.4) +
    # A white diamond with a black edge shows on every fill.
    geom_point(data = cur, aes(as.integer(per), error, shape = err_lab), size = 2.6, fill = "white", stroke = 0.8) +
    facet_wrap(~panel, ncol = 1L) +   # one y-axis scale for comparing the panels
    # The legend lists the parts top to bottom, as a bar shows them.
    scale_fill_manual(values = fills, breaks = lv[c(2L, 1L, 3L, 4L)], name = NULL, drop = FALSE) +
    scale_shape_manual(values = setNames(23, err_lab), name = NULL) +
    scale_x_continuous(breaks = seq_along(levels(cur$per)), labels = levels(cur$per), expand = expansion(add = 0.6)) +
    labs(x = "7-day period ending", y = "Error (cases)") +
    guides(fill = guide_legend(ncol = 1L, order = 1), shape = guide_legend(order = 2)) +
    .theme_cyc() +
    theme(panel.grid = element_blank(), legend.position = "top", legend.box = "vertical", legend.justification = "left",
          legend.box.just = "left", legend.margin = margin(0, 0, 0, 0), strip.background = element_blank(),
          # The bars and the diamond are two legends. One key height and spacing keep the rows evenly spaced.
          legend.key.height = unit(14, "pt"), legend.key.spacing.y = unit(5, "pt"), legend.spacing.y = unit(5, "pt"),
          strip.text = element_text(hjust = 0), axis.text.x = element_text(angle = 45, hjust = 1))
  ref_short <- sub(" date$", "", cfg$reference_label)
  title <- paste0("Parts of the nowcast error by 7-day period of ", ref_short, ", ", .season_label(year, cfg), " season")
  caption <- paste(
    .parts_runs(parts, "Each bar splits the error for one 7-day period into four parts"),
    sprintf("The error is the median of the nowcast's draws minus the final eventual total (cases reported within %d days of the %s).",
            days, cfg$reference_label),
    sprintf(paste("Blue shows the cases reported so far, scaled up by the proportion the delay estimate expects to have",
                  "been reported, minus the eventual total of cases reported within %d days."), md),
    sprintf("White shows the amount the method adds to each %s, summed over the 7-day period.", cfg$reference_label),
    "The method adds this amount to give dates with no reports yet a positive nowcast, and adds an amount to every",
    "date, whatever its count. The amount is largest for the most recent dates and grows as the delay estimate slows.",
    "Gray shows the median of the nowcast's draws minus its point estimate.",
    sprintf("Orange shows reports on days %d–%d, beyond the period estimated by the nowcast settings.", md + 1L, days),
    "These reports count only toward the final eventual total and therefore appear below zero.")
  list(plot = p, title = title, caption = caption,
       data = cur[, .(period, horizon, delay_part, added, draws, late, error)])
}

# Spreads label positions `y` at least `gap` apart, keeping them within [lo, hi], so labels
# stacked beside a column never overlap.
.spread_labels <- function(y, gap, lo, hi) {
  if (length(y) < 2L) return(pmin(pmax(y, lo), hi))
  o <- order(y); z <- y[o]
  for (i in seq_along(z)[-1]) z[i] <- max(z[i], z[i - 1L] + gap)
  if (z[length(z)] > hi) z <- z - (z[length(z)] - hi)
  for (i in rev(seq_len(length(z) - 1L))) z[i] <- min(z[i], z[i + 1L] - gap)
  y[o] <- z; y
}

# One nowcast's error drawn as two columns of cases. The left column builds the nowcast:
# the cases reported so far (R), scaled up by the delay estimate to S, plus the amount the
# method adds to the point estimate P, then the step from P to the reported nowcast M.
# The right column is the eventual total E plus the reports after max_delay, reaching the
# final eventual total T. A dotted line marks E. The parts of the error use the error-parts
# colors (blue and gray fall below E when the nowcast is too low), and the error is the gap
# between the column tops (M - T).
plot_error_schematic <- function(parts, period, horizon = 0L) {
  d <- attr(parts, "days"); md <- d[["max_delay"]]; days <- d[["final"]]
  # Local copies, because inside parts[...] the names period and horizon mean the columns.
  want_p <- as.Date(period); want_h <- as.integer(horizon)
  r <- parts[period == want_p & horizon == want_h]
  if (nrow(r) != 1L) {
    # Names what to enter: the weekday periods end on and the nearest periods at this horizon.
    have <- sort(unique(parts[horizon == want_h, period]))
    hint <- if (!length(have))
      sprintf(" parts has horizons %s.", .and_list(sort(unique(parts$horizon))))
    else sprintf(" Periods end on %ss. The nearest are %s.", .weekday_name(attr(parts, "weekday")),
                 .and_list(.us_date(sort(have[order(abs(as.integer(have - want_p)))][seq_len(min(2L, length(have)))]))))
    stop("parts has no row for the period ending ", .us_date(want_p), " at horizon ", want_h, ".",
         hint, call. = FALSE)
  }
  fills <- .parts_fills(md, days); obs <- "#cfc4e6"   # observed counts; checked against the part colors
  Rr <- r$seen; E <- r$eventual; T <- r$final; S <- r$scaled; P <- r$point; M <- r$nowcast
  num <- function(v) trimws(formatC(v, format = "fg", digits = 3))
  sgn <- function(v) sub("-", "\u2212", sprintf(if (abs(v - round(v)) < 0.05) "%+.0f" else "%+.1f", v), fixed = TRUE)
  # Label text scales with CFG$fig_font_size, like the axis text, so it keeps its size relative
  # to the axis text in the session and in save_cyc_fig().
  lab_size <- .label_size(0.8)
  # The spacing leaves room for fonts wider than Arial, such as DejaVu Sans on Linux.
  x1 <- 1; x2 <- 3.1; w <- 0.27; bx <- x1 + w + 0.1; ex <- 4.62
  top <- max(P, M, T); gap <- 0.085 * top
  segs <- data.table(x = c(x1, x1, x2, x2, x1), lo = c(0, Rr, 0, E, S), hi = c(Rr, min(S, E), E, T, P),
                     fill = c(obs, obs, obs, fills[[4]], fills[[2]]))
  # The scaled-up count's overshoot above E is the delay-estimate part; a shortfall is a dashed gap.
  over <- S >= E
  p <- ggplot() +
    annotate("segment", x = x1 - w, xend = x2 + w, y = E, yend = E, linetype = "dotted", colour = "grey30") +
    geom_rect(data = segs[hi > lo], aes(xmin = x - w, xmax = x + w, ymin = lo, ymax = hi), fill = segs[hi > lo]$fill,
              colour = "black", linewidth = 0.25) +
    annotate("rect", xmin = x1 - w, xmax = x1 + w, ymin = min(S, E), ymax = max(S, E),
             fill = if (over) fills[[1]] else NA, colour = fills[[1]], linewidth = if (over) 0.25 else 0.6,
             linetype = if (over) "solid" else "dashed") +
    annotate("segment", x = x1 - w, xend = x1 + w, y = M, yend = M, linewidth = 1.1)
  # The arrow from P to M: a shaft plus a filled head with no outline, whose point lands
  # exactly on the nowcast's dotted line (an outlined head overshoots the line).
  ax <- bx + 0.02; hh <- min(0.035 * top, abs(P - M)); dir <- sign(M - P)
  if (abs(P - M) > 0.05)
    p <- p + annotate("segment", x = ax, xend = ax, y = P, yend = M - dir * hh, colour = fills[[3]],
                      linewidth = 1.2, lineend = "butt") +
      annotate("polygon", x = c(ax - 0.035, ax + 0.035, ax), y = c(M - dir * hh, M - dir * hh, M),
               fill = fills[[3]], colour = NA)
  p <- p +
    annotate("segment", x = bx, xend = bx, y = Rr, yend = S, linewidth = 0.5) +
    annotate("segment", x = bx - 0.05, xend = bx, y = c(Rr, S), yend = c(Rr, S), linewidth = 0.5)
  # Labels left of the left column, right of the left column, and right of the right column.
  # The letters and differences match the appendix equations.
  fml <- function(a, b, v) sprintf("%s \u2212 %s = %s", a, b, sgn(v))
  left <- data.table(y = c(Rr / 2, (Rr + min(S, E)) / 2, (S + E) / 2, (S + P) / 2, P),
                     lab = c(sprintf("Cases reported\nso far, %s", num(Rr)),
                             sprintf("Up to the eventual\ntotal, %s", sgn(min(S, E) - Rr)),
                             sprintf("%s the eventual\ntotal, %s", if (over) "Above" else "Short of", fml("S", "E", S - E)),
                             sprintf("Amount the method\nadds, %s", fml("P", "S", P - S)),
                             sprintf("Point estimate, P = %s", num(P))))
  mid <- data.table(y = c((Rr + S) / 2, max(P, M) + 0.4 * gap),
                    lab = c(sprintf("Cases scaled up by\nthe delay estimate\nto S = %s, %s", num(S), sgn(S - Rr)),
                            sprintf("Median minus the point\nestimate, %s", fml("M", "P", M - P))))
  right <- data.table(y = c(E / 2, (E + T) / 2),
                      lab = c(sprintf("Eventual total within\n%d days, E = %s", md, num(E)),
                              sprintf("Reports on days\n%d\u2013%d, %s", md + 1L, days, fml("T", "E", T - E))))
  # The error label sits left of the error line, in the space above the right column: beside
  # the line when the nowcast is too high, and above T when the nowcast is too low.
  err_y <- if (M >= T) (T + M) / 2 else T + 0.25 * gap
  ylim_hi <- max(top + 1.4 * gap, if (M < T) T + 2.4 * gap)
  left[,  y := .spread_labels(y, gap, gap / 2, ylim_hi - gap / 2)]
  mid[,   y := .spread_labels(y, 1.3 * gap, gap / 2, ylim_hi - gap / 2)]
  # The labels beside the right column stay below T's dotted line.
  right[, y := .spread_labels(y, gap, gap / 2, min(ylim_hi, T) - gap / 2)]
  # Labels on a white box with no border, drawn after the dotted lines, so a line that
  # crosses a label (small parts crowd them together) passes behind its text.
  lab_text <- function(dt, x, h) annotate("label", x = x, y = dt$y, label = dt$lab, hjust = h, size = lab_size,
                                          lineheight = 0.85, fill = "white", border.colour = NA,
                                          label.padding = unit(0.1, "lines"))
  p <- p +
    annotate("segment", x = c(x1 + w, x2 + w), xend = ex, y = c(M, T), yend = c(M, T), linetype = "dotted", colour = "grey30") +
    lab_text(left, x1 - w - 0.06, 1) + lab_text(mid, bx + 0.04, 0) + lab_text(right, x2 + w + 0.06, 0) +
    annotate("segment", x = ex, xend = ex, y = T, yend = M, linewidth = 0.6) +
    annotate("point", x = ex, y = M, shape = 23, size = 2.6, fill = "white", stroke = 0.8) +
    annotate("text", x = ex - 0.08, y = err_y, hjust = 1, vjust = if (M >= T) 0.5 else 0, size = lab_size,
             lineheight = 0.85,
             label = sprintf("Error, the nowcast\nminus the final\neventual total,\n%s", fml("M", "T", M - T))) +
    annotate("text", x = c(x1, x2), y = -0.06 * top, vjust = 1, size = lab_size, lineheight = 0.85,
             label = c(sprintf("Nowcast, M = %s", num(M)), sprintf("Final eventual total\nwithin %d days, T = %s", days, num(T)))) +
    scale_x_continuous(breaks = NULL, limits = c(-0.75, 4.75), expand = expansion(0)) +
    scale_y_continuous(limits = c(0, ylim_hi), breaks = pretty(c(0, top)), expand = expansion(0), oob = scales::oob_keep) +
    coord_cartesian(clip = "off") +
    labs(x = NULL, y = "Cases") +
    .theme_cyc() +
    theme(panel.grid = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank(),
          panel.border = element_blank(), axis.line.y = element_line(linewidth = 0.3),
          plot.margin = margin(5.5, 5.5, 5 * lab_size * .pt, 5.5))
  title <- sprintf("Parts of the error for one nowcast, 7-day period ending %s", .us_date(r$period))
  caption <- paste(
    sprintf("The error in the %s nowcast for the 7-day period ending %s, is split into parts.",
            sub(" [(].*", "", .horizon_adj(r$horizon)), .us_date(r$period)),
    "The left column builds the nowcast from the cases reported so far, and the right column shows the cases eventually reported.",
    # M can fall below E when the nowcast is too low, and then the E line is not the lowest.
    sprintf("The %sdotted line, at E = %s, joins the two columns and marks the eventual total within %d days.",
            if (M >= E) "lowest " else "", num(E), md),
    "The error is the gap between the tops of the two columns.",
    "S, P, and the differences that use S or P are shown to one decimal place, and the other values are whole cases.")
  b <- data.table(part = factor(c(names(fills), "Error"), levels = c(names(fills), "Error")),
                  from = c(E, S, P, E, T), to = c(S, P, M, T, M),
                  val = c(S - E, P - S, M - P, T - E, M - T))
  list(plot = p, title = title, caption = caption, data = b)
}

# ===========================================================================
# SUMMARY NUMBERS (from the evaluation). Each number the manuscript takes from the data,
# one row per number, labeled with its topic and statement. asof is the date for the
# current nowcast (one model call).
summary_numbers <- function(fit, dt, cfg, asof = NULL) {
  dt <- as.data.table(dt); h <- fit$history
  pp <- .pi_pct(.pi_levels(cfg)); po <- pp[2]       # the outer level labels the misses row
  cov_col <- function(lv) sprintf("cover%d_pct", lv)
  out <- list()
  add <- function(topic, statement, value)
    out[[length(out) + 1L]] <<- data.table(topic = topic, statement = statement,
                                           value = as.character(value))
  pct <- function(x) sprintf("%.1f%%", x)
  val <- function(...) suppressWarnings(suppressMessages(validate_cyc(h, cfg, season_only = TRUE,
                                                                      dropped = fit$dropped_asof, ...)))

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
        add("current nowcast", sprintf("%d%% prediction interval", pp[1]), sprintf("%d-%d", round(ld$lo_in), round(ld$hi_in)))
        add("current nowcast", sprintf("%d%% prediction interval", po), sprintf("%d-%d", round(ld$lo_out), round(ld$hi_out)))
      }
      r <- attr(b, "retro")
      if (!is.null(r) && !anyNA(r))
        add("current nowcast", "retrospective nowcasts used for the prediction intervals",
            sprintf("%d of %d", r[["used"]], r[["expected"]]))
    }
  }

  # The past seasons, at the provisional standard.
  vt <- val(years = cfg$past_years)
  bh <- as.data.table(vt$by_horizon)
  for (lv in pp) {
    add("past seasons", sprintf("pooled %d%% coverage, same week", lv), pct(bh[horizon == 0][[cov_col(lv)]]))
    add("past seasons", sprintf("pooled %d%% coverage, 1 week prior", lv), pct(bh[horizon == 7][[cov_col(lv)]]))
  }
  yh <- as.data.table(vt$by_year_horizon)[horizon == 7]
  for (lv in pp) for (i in seq_len(nrow(yh)))
    add("past seasons", sprintf("%d%% coverage, 1 week prior, %d", lv, yh$epiyear[i]), pct(yh[[cov_col(lv)]][i]))
  w <- as.data.table(vt$wis)
  add("past seasons", "prediction interval width as a percentage of WIS, same week", pct(100 * w[horizon == 0, dispersion / wis]))
  add("past seasons", "under-prediction as a percentage of WIS, 1 week prior", pct(100 * w[horizon == 7, underprediction / wis]))
  # Uses the pooled rows of the run-day table, which keeps numbers in agreement with the
  # printed table.
  rd <- run_day_table(vt)
  ke <- rd[run_day == "Weekend"]; kd <- rd[run_day == "Weekday"]
  add("run day", "mean WIS, weekend vs. weekday runs", sprintf("%.2f vs. %.2f", ke$wis, kd$wis))
  add("run day", "reported at run time, weekend vs. weekday runs",
      sprintf("%.1f%% vs. %.1f%%", ke$completeness_pct, kd$completeness_pct))
  add("run day", "MAE, weekend vs. weekday runs", sprintf("%.2f vs. %.2f", ke$mae, kd$mae))
  # For the bands just below and at the minimum count, the nowcast's error against the
  # reported count's. The minimum count is chosen on the past seasons and checked on
  # the current one.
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
      add("minimum count", sprintf("same-week error, %s, %s reported", which_seasons, lab),
          if (length(i)) sprintf("%.1f nowcast vs. %.1f reported (n = %d), nowcast mean error %+.1f",
                                 rb$mae_nowcast[i], rb$mae_reported[i], rb$n[i], rb$me_nowcast[i])
          else "no nowcasts in this band")
    }
  }
  floor_rows(vt, sprintf("%s, %d-day standard", paste(range(cfg$past_years), collapse = "-"),
                         cfg$max_delay))
  add("method", "delay window, adopted setting (days)",
      .delay_window(cfg$scale_factor, cfg$prop_delay, cfg$max_delay))

  # The current season, at both standards.
  hy <- cfg$current_year
  vr <- val(years = hy)
  vf <- val(years = hy, standard = "final")
  floor_rows(vr, sprintf("%d, %d-day standard", hy, cfg$max_delay))
  floor_rows(vf, sprintf("%d, %d-day standard", hy, cfg$eventual_days_final))
  for (lv in pp) for (hz in c(0L, 7L))
    add("current season", sprintf("%d %d%% coverage, %s, %d-day standard", hy, lv,
                      if (hz == 0L) "same week" else "1 week prior", cfg$max_delay),
        pct(as.data.table(vr$by_horizon)[horizon == hz][[cov_col(lv)]]))
  m7 <- as.data.table(vr$scores)[horizon == 7L]
  add("current season", sprintf("%d nowcasts scored, 1 week prior, %d-day standard", hy, cfg$max_delay),
      nrow(m7))
  add("current season", sprintf("%d %d%% misses, 1 week prior, %d-day standard", hy, po, cfg$max_delay),
      sprintf("%d above, %d below", sum(m7$eventual > m7$hi_out), sum(m7$eventual < m7$lo_out)))
  for (lv in pp) for (hz in .cyc_horizons(cfg))
    add("current season", sprintf("%d %d%% coverage, horizon %d days, %d-day standard", hy, lv, hz, cfg$eventual_days_final),
        pct(as.data.table(vf$by_horizon)[horizon == hz][[cov_col(lv)]]))
  # Late reports, on the nowcasts scored by both standards.
  both <- merge(as.data.table(vf$scores),
                as.data.table(vr$scores)[, .(asof, horizon, eventual_prov = eventual)], by = c("asof", "horizon"))
  lt <- both[, .(late = mean(eventual - eventual_prov),
                 shortfall = mean(eventual - observed) - mean(pmax(nowcast - observed, 0))),
             by = horizon][order(horizon)]
  # The late reports per 7-day total are the same at every horizon, and one row reports
  # them (as a range if they ever differ).
  lr <- range(lt$late)
  add("current season", sprintf("cases per 7-day total reported days %d-%d", cfg$max_delay + 1L,
                    cfg$eventual_days_final),
      if (diff(lr) < 0.005) sprintf("%.2f", lr[1]) else sprintf("%.2f to %.2f", lr[1], lr[2]))
  for (i in which(lt$horizon > 0L & lt$shortfall > 0))
    add("current season", sprintf("late reports as a percentage of the shortfall, horizon %d", lt$horizon[i]),
        pct(100 * lt$late[i] / lt$shortfall[i]))
  # Percentage of in-season cases reported after the provisional standard (of those reported
  # within the final one), by season.
  wr <- .period_reporting(dt, cfg, cfg$eventual_days_final)[year %in% c(cfg$past_years, hy)]
  ls <- wr[, .(late = sum(pct_late * cases, na.rm = TRUE) / sum(cases), n = sum(cases)),
           by = .(grp = ifelse(year == hy, as.character(hy), paste(range(cfg$past_years), collapse = "-")))]
  for (i in seq_len(nrow(ls)))
    add("current season", sprintf("%% of cases reported days %d-%d, %s", cfg$max_delay + 1L,
                      cfg$eventual_days_final, ls$grp[i]),
        sprintf("%s of %s cases", pct(ls$late[i]), format(ls$n[i], big.mark = ",")))
  out[[length(out) + 1L]] <- .dropped_rows(fit, cfg, dt)
  # In-season as-of dates whose prediction intervals rest on fewer retrospective nowcasts
  # than the settings specify, by season (nowcast_status_table() by month).
  ns <- .asof_status(fit)[(nowcast_made), .(fewer = sum(n_retro_used < n_retro_expected), made = .N,
                                            fewest = min(n_retro_used), all = max(n_retro_expected)),
                          by = season]
  for (i in seq_len(nrow(ns)))
    add("retrospective nowcasts",
        sprintf("%s season: dates with fewer retrospective nowcasts than specified (fewest made)",
                .season_label(ns$season[i], cfg)),
        sprintf("%d of %d (%d of %d)", ns$fewer[i], ns$made[i], ns$fewest[i], ns$all[i]))
  rbindlist(out)
}

# Summary rows for the as-of dates whose model call failed, by season and reason. Those
# dates are missing from every score. With dt, the same-day reason is shown as the
# same-day reports around the dates, matching numbers_sweep.
.dropped_rows <- function(fit, cfg, dt = NULL) {
  row <- function(statement, value)
    data.table(topic = "dates with no nowcast", statement = statement, value = value)
  if (!nrow(fit$dropped_asof)) return(row("as-of dates whose model call failed", "none"))
  dr <- as.data.table(fit$dropped_asof)[, season := .season_of_date(asof, cfg)]
  g  <- dr[, .(n = .N, from = min(asof), to = max(asof)), by = .(season, reason)][order(season, from)]
  sd <- if (!is.null(dt)) sort(unique(dt[report_date == reference_date & count > 0, reference_date]))
  rbindlist(lapply(seq_len(nrow(g)), function(i) {
    s   <- .season_label(g$season[i], cfg)
    rng <- .us_range(g$from[i], g$to[i])
    # Consecutive dates read as one range, matching numbers_sweep.
    dates <- row(sprintf("%s season: dates with no nowcast", s),
                 if (g$n[i] == as.integer(g$to[i] - g$from[i]) + 1L)
                   sprintf("%s (%d %s)", rng, g$n[i], if (g$n[i] == 1L) "day" else "days")
                 else sprintf("%d days from %s", g$n[i], rng))
    if (!is.null(dt) && grepl("needs to estimate the reporting delay", g$reason[i], fixed = TRUE)) {
      bef <- sd[sd < g$from[i]]
      aft <- sd[sd >= g$from[i]]
      why <- row(sprintf("%s season: last same-day report before, first on or after", s),
                 sprintf("%s; %s", if (length(bef)) .us_date(max(bef)) else "none",
                         if (length(aft)) .us_date(min(aft)) else "none"))
    } else why <- row(sprintf("%s season: reason", s), g$reason[i])
    rbind(dates, why)
  }))
}

# ===========================================================================
# RUN  -- run everything above this line once, then run the steps below one at a time.
# Before the season, run Steps 1 and 2 to evaluate the past seasons. After it, also
# run Step 3 to evaluate the season that just ended. Lines starting with ## explain a
# step. To run an optional line, such as saving a figure, remove the # from its start.
# ===========================================================================
if (!exists("dt_cyc"))
  stop("No case data loaded. Run nowcast.R first, at least through Step 1.")

## ---- Step 1: nowcasts as of each past date, all seasons (cached) ----------------
## Loads past_nowcasts.rds, or rebuilds the file (which can take an hour or more) when the
## data, settings, code, or baselinenowcast version changed. To force a rebuild, set
## rebuild = TRUE.
fit_cyc <- get_cyc_fit(dt_cyc, CFG, rebuild = FALSE)
## By season and month, the as-of dates with no nowcast, and those whose prediction
## intervals rest on fewer retrospective nowcasts than the settings specify. A date with no
## nowcast is missing from every score. nowcast_status_detail() lists each of those dates
## and gives the reason for each date with no nowcast.
print(nowcast_status_table(fit_cyc))
print(nowcast_status_detail(fit_cyc), nrows = 500)
fig_status <- plot_nowcast_status(fit_cyc, CFG); fig_status$plot; print_caption(fig_status)
# fwrite(fit_cyc$asof_status, "nowcast_status_by_asof.csv")   # every as-of date, to share
# save_cyc_fig("nowcast_status.png", fig_status$plot, width = 6.5, height = 7, max_px = Inf)

## ---- Step 2: the past seasons -----------------------------------------------
## The past seasons, compared with eventual totals that include reports within max_delay
## days.
val_past <- validate_cyc(fit_cyc$history, CFG, years = CFG$past_years, season_only = TRUE,
                         dropped = fit_cyc$dropped_asof)
print(val_past$eval_period)         # reference-date span of what was scored
## The main results, coverage and completeness by horizon. The columns are
##   n, the nowcasts scored
##   cover<level>_pct, one column for each level in CFG$pi_levels (cover50_pct and
##     cover80_pct by default), the % of eventual totals inside that prediction interval
##   completeness_pct, the % of the eventual total reported by the as-of date
##   to_come_actual and to_come_nowcast, the cases still to come, actual and nowcasted
##   n_withheld, the most recent week's nowcasts the display withholds (fewer than
##     CFG$min_obs_nowcast cases reported)
print(.rounded(val_past$by_horizon))
print(.rounded(val_past$by_year_horizon))     # the coverage, by season
## Use this table to choose CFG$min_obs_nowcast. The table compares the accuracy of the nowcast
## and of the reported count for the most recent week, by the number of cases reported so
## far. Choose the smallest count at which the "Closer to the eventual total" row reads
## "nowcast".
print(reported_band_table(val_past), row.names = FALSE)
## Nowcast quality by run day, at the same-week horizon, with weekend (Saturday and
## Sunday) and weekday runs pooled in the last two rows. The columns are
##   run_day, the day the nowcast is run (it uses reports through the day before)
##   n, the runs made on that day
##   completeness_pct, the % of the eventual total reported at run time
##   wis, the mean weighted interval score
##   mae, the mean absolute error of the nowcast, in cases
print(.rounded(run_day_table(val_past)), row.names = FALSE)
## Coverage and the WIS decomposition by horizon, and nowcast quality by run day.
fig_cov_wis <- plot_coverage_wis(val_past);        fig_cov_wis$plot; print_caption(fig_cov_wis)
fig_runday  <- plot_weekday_diagnostics(val_past); fig_runday$plot;  print_caption(fig_runday)
# save_cyc_fig("coverage_wis_by_horizon.png", fig_cov_wis$plot, width = 6.5, height = 6.5)
# save_cyc_fig("run_day.png", fig_runday$plot, width = 5, height = 5.5, max_px = Inf)

## ---- Step 3: after the current season ends ---------------------------------------
## Every season, compared with eventual totals that include reports within
## eventual_days_final days. Shows cases, reporting delay, and log-scale WIS for
## each week's 7-day period, with the current season against the past ones. Each period
## ends on the weekday in CFG$review_weekday. To check that the figure's pattern holds on
## another weekday, remove the # from the fig_review_alt line below and set weekday to any
## day (0 = Sunday through 6 = Saturday). To move the figure, the post-season flipbook, and
## the late-report row of numbers to another weekday, change CFG$review_weekday.
val_all <- validate_cyc(fit_cyc$history, CFG, years = c(CFG$past_years, CFG$current_year),
                        season_only = TRUE, standard = "final", dropped = fit_cyc$dropped_asof)
fig_review <- plot_season_review(dt_cyc, val_all, CFG); fig_review$plot; print_caption(fig_review)
# save_cyc_fig("season_review.png", fig_review$plot, width = 6.5, height = 5.5)
# fig_review_alt <- plot_season_review(dt_cyc, val_all, CFG, weekday = 3L); fig_review_alt$plot; print_caption(fig_review_alt)
## Checks min_obs_nowcast on the season that just ended, with both eventual totals. Check
## each band's n, since the low bands may be small.
val_cur   <- validate_cyc(fit_cyc$history, CFG, years = CFG$current_year, season_only = TRUE,
                         dropped = fit_cyc$dropped_asof)
val_cur30 <- validate_cyc(fit_cyc$history, CFG, years = CFG$current_year, season_only = TRUE,
                         standard = "final", dropped = fit_cyc$dropped_asof)
## Coverage and completeness by horizon for the season that just ended, at both standards.
print(.rounded(val_cur$by_horizon))         # reports within max_delay days
print(.rounded(val_cur30$by_horizon))       # reports within eventual_days_final days
fig_cov_wis_cur <- plot_coverage_wis(val_cur30); fig_cov_wis_cur$plot; print_caption(fig_cov_wis_cur)
# save_cyc_fig("coverage_wis_by_horizon_current.png", fig_cov_wis_cur$plot, width = 6.5, height = 6.5)
print(reported_band_table(val_cur), row.names = FALSE)     # reports within max_delay days
print(reported_band_table(val_cur30), row.names = FALSE)   # reports within eventual_days_final days
## Post-season flipbook, with one nowcast per week of the season against the final eventual
## totals (one model call per frame).
fb_post <- make_postseason_flipbook(dt_cyc, CFG); fb_post$plot; print_caption(fb_post)
# cat(strwrap(fb_post$video_caption, 90), sep = "\n")   # the caption for the animation
# for (p in fb_post$plots) print(p)    # page through every frame
# make_postseason_flipbook(dt_cyc, CFG, save_gif = TRUE, save_grid = TRUE)
## Splits each same-week and 1-week-prior nowcast's error into parts, and compares the
## percentage reported with the percentage the delay estimate expected (actual_pct and
## delay_pct). parts has each period's values.
parts <- error_parts(dt_cyc, val_all, CFG)
print(parts[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 1) else v)], nrows = 200)
fig_parts  <- plot_error_parts(parts, CFG);    fig_parts$plot;  print_caption(fig_parts)
# save_cyc_fig("error_parts.png", fig_parts$plot, width = 6.5, height = 7)
## One nowcast's error drawn as two columns of cases. The period must be one of parts$period,
## which end on CFG$review_weekday unless error_parts() is given another weekday. horizon is
## 0L for the same-week nowcast or 7L for the 1-week-prior nowcast. By default, the period
## is the one whose same-week nowcast was furthest above its final eventual total, which
## shows the amount the method adds at its largest. In our data, this is the period ending
## August 4, 2026. To show another period, uncomment the second line and give one of
## parts$period.
schem_period <- parts[horizon == 0L][which.max(error), period]
# schem_period <- "2026-06-16"
fig_schem <- plot_error_schematic(parts, schem_period, horizon = 0L); fig_schem$plot; print_caption(fig_schem)
# save_cyc_fig("error_schematic.png", fig_schem$plot, width = 6.5, height = 4.6)

## ---- Step 4: summary numbers -------------------------------------------------------
## Every number the manuscript quotes from this evaluation, labeled by topic. The current
## nowcast is as of CFG$asof (yesterday when NULL).
numbers <- summary_numbers(fit_cyc, dt_cyc, CFG, asof = cyc_asof(CFG))
print(numbers, nrows = 200)
