# =============================================================================
# Parameter sweep. Scores each combination of scale_factor and prop_delay over
# in-season as-of dates, using one reporting triangle and the nowcast functions in
# cyc_nowcast.R.
#
# Uses the settings, functions, and data loaded by cyc_nowcast.R. Run that file first.
#
# Requires: data.table, ggplot2, baselinenowcast, scoringutils.
# =============================================================================

suppressWarnings(suppressMessages(library(data.table)))
if (!exists("CFG") || !exists(".cyc_asof_draws"))
  stop("Run cyc_nowcast.R first: this script uses its settings and functions.")

# Functions that produce a sweep object. Their fingerprint is stamped on the sweep to
# detect one built by older code. score_sweep() is left out because it only reads the
# sweep, and including it would mark saved sweeps out of date after every scoring edit.
.SWEEP_FNS <- c("sweep_scale", ".sweep_asofs",
                ".cyc_asof_draws", ".with_seed", ".cyc_extract_horizons", ".cyc_full_triangle",
                ".cyc_snapshot", ".trim_to_recent", ".hist_rows", ".cyc_eventual")

.sweep_fingerprint <- function() .history_fingerprint(.SWEEP_FNS, env = globalenv())

# ---------------------------------------------------------------------------
# The as-of dates a sweep runs on. They are in season (CFG$season_months), in `years`
# (by the Wednesday of each date's 7-day window), and at least max_delay days before
# the last report. Weeks without an eventual total are dropped when the sweep is
# scored. sweep_scale() and plan_sweep() both use this, so the plan counts the dates
# actually run.
# `years` defaults to the training seasons. The holdout season is left out unless
# asked for.
.sweep_asofs <- function(rt, cfg, years = cfg$train_years) {
  rn <- as.Date(rownames(rt))
  rn <- rn[.in_season(rn, cfg)]
  rn <- rn[rn <= max(as.Date(rownames(rt))) - cfg$max_delay]
  if (!is.null(years)) rn <- rn[.mmwr_year(.win_wed(rn)) %in% years]
  if (!length(rn)) stop("no eligible in-season as-of dates.")
  rn
}

# ---------------------------------------------------------------------------
# The settings to sweep, as a table with columns scale_factor and prop_delay and one
# row per setting (e.g. from expand.grid()).
.check_grid <- function(spec_grid) {
  g <- as.data.table(spec_grid)
  if (!all(c("scale_factor", "prop_delay") %in% names(g)))
    stop("spec_grid needs columns `scale_factor` and `prop_delay`.")
  unique(g[, .(scale_factor, prop_delay)])
}

# Plans a sweep. Counts the as-of dates and lists the distinct settings a grid implies.
# The model sees only how the training volume is split: total = scale_factor *
# max_delay, n_delay (the delay window, at least max_delay + 1), and retro = total -
# n_delay. Pairs that give the same split are the same model, and $distinct lists one
# of each. sweep_scale() still runs every cell.
plan_sweep <- function(dt, cfg = CFG, spec_grid, years = cfg$train_years) {
  n_asof <- length(.sweep_asofs(.cyc_full_triangle(dt, cfg), cfg, years = years))
  md <- as.integer(cfg$max_delay)
  g <- .check_grid(spec_grid)
  g[, total   := round(scale_factor * md)]
  # floor() matches how the package splits the training volume.
  g[, n_delay := pmax(md + 1L, floor(prop_delay * scale_factor * md))]
  g[, retro   := total - n_delay]
  g[, floored := n_delay == (md + 1L)]

  # A setting is defined by how it splits the training volume.
  g[, dup := duplicated(paste(n_delay, retro))]
  uniq <- g[dup == FALSE][order(n_delay, retro)]

  # needs_rows is the number of reference dates a setting needs at each as-of date.
  # Early in the record there are fewer, and the delay window quietly shrinks, which
  # mixes settings. viable means there are enough past dates to estimate uncertainty.
  uniq[, needs_rows := total]
  uniq[, viable := retro >= 2L]

  list(all = g[order(scale_factor, prop_delay)],
       distinct = uniq, n_asof = n_asof,
       n_cells = nrow(g), n_distinct = nrow(uniq),
       n_viable = sum(uniq$viable))
}

# Runs the sweep: every setting on every eligible in-season as-of date. All seven run
# weekdays are kept, so pooled results average over run days.
# spec_grid gives the settings to run (see .check_grid()), and `years` the seasons
# (see .sweep_asofs()).
sweep_scale <- function(dt, cfg = CFG, spec_grid, years = cfg$train_years,
                        draws = cfg$draws) {
  rt <- .cyc_full_triangle(dt, cfg)
  asofs <- .sweep_asofs(rt, cfg, years = years)

  # Settings are scored at the provisional standard, which is what was known when the
  # parameters were chosen. The post-season check re-scores with rescore_sweep_standard().
  eventual <- .cyc_eventual(dt, cfg, cfg$eventual_days_provisional)
  qcols <- .wis_col(.WIS_PROBS)

  grid <- .check_grid(spec_grid)
  scale_factors <- sort(unique(grid$scale_factor))
  prop_delays   <- sort(unique(grid$prop_delay))
  message("specifications: ", nrow(grid), " (scale_factor ", paste(scale_factors, collapse = ", "),
          "; prop_delay ", paste(prop_delays, collapse = ", "), "), ",
          length(asofs), " as-of dates each")

  out <- list(); fails <- list()
  for (.i in seq_len(nrow(grid))) {
    sf <- grid$scale_factor[.i]; pd <- grid$prop_delay[.i]
    csf <- modifyList(cfg, list(scale_factor = sf, prop_delay = pd, draws = draws))
    for (a in asofs) {
      a <- as.Date(a, origin = "1970-01-01")
      # The package warns each time it uses fewer past nowcasts than allocated. That is
      # expected for the smaller settings, and only that warning is silenced.
      dd <- withCallingHandlers(
        .cyc_asof_draws(dt, csf, a, rt_full = rt),   # trim sized for this setting
        warning = function(w)
          if (grepl("retrospective nowcast times", conditionMessage(w)))
            invokeRestart("muffleWarning"))
      if (is.null(dd)) {
        fails[[length(fails) + 1L]] <-
          data.table(scale_factor = sf, prop_delay = pd, asof = a, stage = "draws",
                     msg = .why_no_nowcast(dt, csf, a, rt_full = rt))
        next
      }
      hh <- tryCatch(.cyc_extract_horizons(dd, dt, csf, a), error = function(e) e)
      if (inherits(hh, "error") || is.null(hh) || !nrow(hh)) {
        fails[[length(fails) + 1L]] <- data.table(
          scale_factor = sf, prop_delay = pd, asof = a, stage = "horizons",
          msg = if (inherits(hh, "error")) conditionMessage(hh) else "no rows")
        next
      }
      hh[, `:=`(scale_factor = sf, prop_delay = pd, asof = a)]
      out[[length(out) + 1L]] <- hh
    }
    message("scale_factor ", sf, " done")
  }
  if (!length(out)) stop("every combination failed.")
  fails <- if (length(fails)) rbindlist(fails) else NULL
  h <- rbindlist(out)
  h <- merge(h, eventual, by = "week_ending")          # drops unmatured weeks
  if (!nrow(h)) stop("no scored rows after joining the eventual totals.")

  # The season (the year of the window's Wednesday) is kept as a column, so seasons can
  # be scored separately or pooled.
  h[, epiyear := .mmwr_year(.win_wed(week_ending))]

  # The run day is the day after the as-of date, since a run uses reports through the
  # day before. Keep this shift the same as in validate_cyc().
  h[, run_wday := factor(.DOW7[(as.POSIXlt(asof)$wday + 1L) %% 7L + 1L],
                         levels = .DOW7)]

  # One row per quantile, with scoringutils 2.x column names.
  long <- melt(h, id.vars = c("scale_factor", "asof", "horizon", "week_ending",
                              "epiyear", "run_wday", "prop_delay", "observed", "eventual"),
               measure.vars = qcols, variable.name = "qcol", value.name = "predicted")
  long[, quantile_level := .WIS_PROBS[match(as.character(qcol), qcols)]]
  long[, `:=`(model = paste0("sf", scale_factor, "_pd", prop_delay), qcol = NULL)]
  setnames(long, "eventual", "observed_eventual")
  setnames(long, "observed", "reported_so_far")
  setnames(long, "observed_eventual", "observed")

  # Point and coverage summaries, computed here. WIS comes from score_sweep().
  lv <- .pi_levels(cfg); qq <- c((1-lv[1])/2, 1-(1-lv[1])/2, (1-lv[2])/2, 1-(1-lv[2])/2)
  nm <- .wis_col(qq)
  .summ <- function(by) {
    x <- h[, .(n = .N,
               bias_pct   = round(100 * (mean(nowcast) / mean(eventual) - 1), 1),
               inc_pred   = round(mean(pmax(nowcast - observed, 0)), 2),
               inc_actual = round(mean(eventual - observed), 2),
               cov_in     = round(100 * mean(eventual >= get(nm[1]) & eventual <= get(nm[2])), 1),
               cov_out    = round(100 * mean(eventual >= get(nm[3]) & eventual <= get(nm[4])), 1)),
           by = by]
    setorderv(x, by)
    x[]
  }

  # Records what produced the object, so score_sweep() can refuse a mismatch.
  stamp <- list(fingerprint = .sweep_fingerprint(), built = Sys.time(),
                scale_factors = scale_factors, prop_delays = prop_delays, draws = draws,
                years = years, eventual_days = cfg$eventual_days_provisional,
                max_delay = cfg$max_delay, pi_levels = lv, cols = names(long))

  list(stamp = stamp,
       summary        = .summ(c("scale_factor", "prop_delay", "horizon")),
       summary_season = .summ(c("epiyear", "scale_factor", "prop_delay", "horizon")),
       summary_runday = .summ(c("run_wday", "scale_factor", "prop_delay", "horizon")),
       long = long[], wide = h[], fails = fails,
       scale_factors = scale_factors, pi_levels = lv)
}

# ---------------------------------------------------------------------------
# Re-scores a saved sweep against the other standard without re-running it. The draws
# never see the eventual totals, so only those totals and the summaries built on them
# change. Pass the dt and cfg the sweep was built with. `standard` is "provisional" (as
# selected) or "final" (the post-season check). If the code that built sw has changed
# since, score with allow_stale = TRUE.
#     sw_30 <- rescore_sweep_standard(sw_grid, dt_cyc, CFG, standard = "final")
#     sc_30 <- score_sweep(sw_30, allow_stale = TRUE)
rescore_sweep_standard <- function(sw, dt, cfg = CFG, standard = c("provisional", "final")) {
  standard <- match.arg(standard)
  days <- if (standard == "final") cfg$eventual_days_final else cfg$eventual_days_provisional
  if (is.null(sw$wide) || is.null(sw$long))
    stop("sw is missing $wide/$long, so the draws are not retained and it ",
         "cannot be re-scored without a re-run.")
  eventual <- .cyc_eventual(dt, cfg, days)           # (week_ending, eventual)
  setnames(eventual, "eventual", "eventual_new")

  w  <- as.data.table(copy(sw$wide))
  lg <- as.data.table(copy(sw$long))
  old_by_week <- unique(w[, .(week_ending, eventual_old = eventual)])   # for the change count

  # If weeks were gained or lost, the sweep needs a re-run, not a re-score.
  miss <- setdiff(unique(w$week_ending), eventual$week_ending)
  if (length(miss))
    stop(length(miss), " swept week(s) have no eventual total under the current .cyc_eventual() ",
         "(e.g. ", format(min(miss)), "). The set of weeks changed, not just ",
         "its values; re-run the sweep rather than re-scoring.")

  w[eventual,  eventual    := i.eventual_new, on = "week_ending"]   # sw$wide$eventual
  lg[eventual, observed := i.eventual_new, on = "week_ending"]   # sw$long$observed is the eventual total

  # Recomputes the summaries built on the eventual totals, exactly as sweep_scale() does.
  lv <- .pi_levels(cfg)
  qq <- c((1-lv[1])/2, 1-(1-lv[1])/2, (1-lv[2])/2, 1-(1-lv[2])/2)
  nm <- .wis_col(qq)
  .summ <- function(by) {
    x <- w[, .(n = .N,
               bias_pct   = round(100 * (mean(nowcast) / mean(eventual) - 1), 1),
               inc_pred   = round(mean(pmax(nowcast - observed, 0)), 2),
               inc_actual = round(mean(eventual - observed), 2),
               cov_in     = round(100 * mean(eventual >= get(nm[1]) & eventual <= get(nm[2])), 1),
               cov_out    = round(100 * mean(eventual >= get(nm[3]) & eventual <= get(nm[4])), 1)),
           by = by]
    setorderv(x, by)
    x[]
  }

  sw$wide           <- w[]
  sw$long           <- lg[]
  sw$summary        <- .summ(c("scale_factor", "prop_delay", "horizon"))
  sw$summary_season <- .summ(c("epiyear", "scale_factor", "prop_delay", "horizon"))
  sw$summary_runday <- .summ(c("run_wday", "scale_factor", "prop_delay", "horizon"))
  chg <- merge(old_by_week, eventual, by = "week_ending")[eventual_old != eventual_new]
  sw$rescored <- list(when = Sys.time(), standard = standard, eventual_days = days,
                      n_weeks_changed = nrow(chg),
                      note = "eventual totals replaced via rescore_sweep_standard()")
  message("re-scored against the ", standard, " eventual totals (", days, " days): ", nrow(chg), " of ",
          nrow(old_by_week), " distinct weeks changed value.")
  sw
}

# ---------------------------------------------------------------------------
# Checks that sw$long (the table scoringutils scores) is an exact reshape of sw$wide.
# Every quantile must be on its own row with the right level, and every row's observed
# value must equal its eventual total. Levels are read from the column names, separately
# from the lookup sweep_scale() used, so a mislabeled level fails here. Stops on any
# mismatch.
.check_long_matches_wide <- function(sw) {
  key <- c("scale_factor", "prop_delay", "asof", "horizon")
  w   <- as.data.table(sw$wide)
  qc  <- grep("^q[0-9]{3}$", names(w), value = TRUE)
  if (anyDuplicated(w[, ..key])) stop("sw$wide has duplicate rows per ", paste(key, collapse = "/"), ".")
  ww <- melt(w[, c(key, "eventual", qc), with = FALSE], id.vars = c(key, "eventual"),
             measure.vars = qc, variable.name = "qcol", value.name = "pred_wide")
  ww[, q1000 := as.integer(substring(as.character(qcol), 2))]
  lg <- as.data.table(sw$long)[, c(key, "quantile_level", "observed", "predicted"), with = FALSE]
  lg[, q1000 := as.integer(round(quantile_level * 1000))]
  if (nrow(lg) != nrow(ww) || anyDuplicated(lg[, c(key, "q1000"), with = FALSE]))
    stop("sw$long has ", nrow(lg), " rows for ", nrow(ww), " quantiles in sw$wide, or ",
         "repeats one. The table scoringutils scores is not a reshape of sw$wide.")
  m <- merge(ww, lg, by = c(key, "q1000"), all = TRUE)
  bad <- m[is.na(pred_wide) | is.na(predicted) | pred_wide != predicted | eventual != observed]
  if (nrow(bad))
    stop(nrow(bad), " of ", nrow(m), " quantile rows differ between sw$long and sw$wide ",
         "(first: scale_factor ", bad$scale_factor[1], ", prop_delay ", bad$prop_delay[1],
         ", asof ", bad$asof[1], ", horizon ", bad$horizon[1], ", level ", bad$q1000[1] / 1000,
         "). Scores from this sweep cannot be trusted.")
  invisible(TRUE)
}

# WIS from scoringutils, after checking that the table it scores matches the sweep.
#     sc <- score_sweep(sw)
#     sc$scores        # WIS and its parts
# Coverage at the published levels comes from sw$summary, because scoringutils
# defaults to 50% and 90% and this project uses CFG$pi_levels (50% and 80%).
score_sweep <- function(sw, by = c("model", "scale_factor", "prop_delay", "epiyear", "horizon"),
                        allow_stale = FALSE) {
  stopifnot(requireNamespace("scoringutils", quietly = TRUE))
  d <- as.data.frame(sw$long)

  # Stops with a plain error if the sweep was built by different code or has no stamp.
  if (is.null(sw$stamp))
    stop("this sweep object carries no stamp, so it predates the fingerprint ",
         "and cannot be checked. Re-open and run cyc_parameter_sweep.R, then ",
         "rebuild sw before scoring.")
  if (!isTRUE(allow_stale) && !identical(sw$stamp$fingerprint, .sweep_fingerprint()))
    stop("sw was built by a different version of the sweep or nowcast code ",
         "(stamped ", format(sw$stamp$built, "%Y-%m-%d %H:%M"), "). Scoring it ",
         "against the current definitions would mix versions. Rebuild sw, or ",
         "pass allow_stale = TRUE if the difference is known to be immaterial. ",
         "The fingerprint hashes code, not comments.")
  if (!"epiyear" %in% names(d))
    stop("sw$long has no `epiyear`, so it was built by an older sweep_scale(). ",
         "Re-open and run cyc_parameter_sweep.R, then rebuild sw before scoring.")
  .check_long_matches_wide(sw)

  # The forecast unit is the grouping columns present in the sweep.
  fu <- intersect(c("model", "scale_factor", "prop_delay", "epiyear", "run_wday", "asof", "horizon"),
                  names(d))
  by <- intersect(by, names(d))
  fc <- scoringutils::as_forecast_quantile(
          d, forecast_unit = fu,
          observed = "observed", predicted = "predicted",
          quantile_level = "quantile_level")
  s  <- scoringutils::score(fc)
  scores <- scoringutils::summarise_scores(s, by = by)
  list(scores = scores, forecast = fc, raw = s)
}

# ---------------------------------------------------------------------------
# Settings table. For each setting, mean WIS and its parts (from sc$raw) and 50% and
# 80% coverage (from sw$summary_season, which uses the published levels, while sc$raw
# uses 50% and 90%). Weighted over the seasons in `years`, at horizon `hz`.
sweep_table <- function(sw, sc, years = NULL, hz = 0L) {
  raw <- as.data.table(sc$raw)
  if (!is.null(years)) {
    if (!"epiyear" %in% names(raw))
      stop("sc$raw has no epiyear column; re-score the sweep so `by` includes epiyear.")
    raw <- raw[epiyear %in% years]
  }
  comp <- raw[horizon == hz,
              .(wis = round(mean(wis), 2), over = round(mean(overprediction), 2),
                under = round(mean(underprediction), 2), disp = round(mean(dispersion), 2)),
              by = .(scale_factor, prop_delay)]
  ss <- as.data.table(sw$summary_season)
  if (!is.null(years)) ss <- ss[epiyear %in% years]
  cov <- ss[horizon == hz,
            .(cov50 = round(sum(cov_in * n) / sum(n), 1), cov80 = round(sum(cov_out * n) / sum(n), 1)),
            by = .(scale_factor, prop_delay)]
  out <- merge(comp, cov, by = c("scale_factor", "prop_delay"))
  setorder(out, scale_factor, prop_delay)
  out[]
}

# Parameter-selection figure, with one panel per prop_delay and scale_factor on the
# x-axis. The top row shows mean WIS and its over-prediction part. The bottom row shows
# 50% and 80% coverage against dashed target lines. The adopted setting is marked.
# `hz` is the horizon in days.
plot_param_select <- function(sw, sc, years = NULL, hz = 0L,
                              adopted = c(CFG$scale_factor, CFG$prop_delay)) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    message("ggplot2 not available."); return(invisible(NULL))
  }
  library(ggplot2)
  raw <- as.data.table(sc$raw)
  if (!is.null(years)) {
    if (!"epiyear" %in% names(raw))
      stop("sc$raw has no epiyear column; re-score the sweep so `by` includes epiyear.")
    raw <- raw[epiyear %in% years]
  }
  raw <- raw[horizon == hz]
  if (!nrow(raw)) { message("no rows for hz = ", hz); return(invisible(NULL)) }
  sco <- raw[, .(WIS = mean(wis), Overprediction = mean(overprediction)),
             by = .(scale_factor, prop_delay)]
  ss <- as.data.table(sw$summary_season)
  if (!is.null(years)) ss <- ss[epiyear %in% years]
  cov <- ss[horizon == hz, .(cov80 = sum(cov_out * n) / sum(n),
                             cov50 = sum(cov_in  * n) / sum(n)),
            by = .(scale_factor, prop_delay)]
  rlv <- c("Mean WIS and\nover-prediction (cases)", "Prediction interval\ncoverage (%)")
  L1 <- melt(sco, id.vars = c("scale_factor", "prop_delay"),
             measure.vars = c("WIS", "Overprediction"),
             variable.name = "series", value.name = "value")[, row := rlv[1]]
  L2 <- melt(cov, id.vars = c("scale_factor", "prop_delay"),
             measure.vars = c("cov80", "cov50"),
             variable.name = "series", value.name = "value")[, row := rlv[2]]
  long <- rbind(L1, L2)
  long[, row := factor(row, levels = rlv)]
  long[, series := factor(series, levels = c("WIS", "Overprediction", "cov80", "cov50"),
        labels = c("Mean WIS", "Over-prediction", "80% coverage", "50% coverage"))]
  nom  <- data.frame(row = factor(rlv[2], levels = rlv), y = c(50, 80))
  adv  <- data.frame(prop_delay = adopted[2], xa = adopted[1])
  adt  <- data.frame(prop_delay = adopted[2], row = factor(rlv[1], levels = rlv),
                     scale_factor = adopted[1], value = Inf, lab = "adopted")
  # "adopted" sits inside the panel top, on whichever side of its line has more room.
  sx   <- range(long$scale_factor)
  adj  <- if (adopted[1] > mean(sx)) 1.08 else -0.08
  cols <- c("Mean WIS" = "#2a78d6", "Over-prediction" = "#4a3aa7",
            "80% coverage" = "#1baf7a", "50% coverage" = "#eb6834")
  shp  <- c("Mean WIS" = 16, "Over-prediction" = 2, "80% coverage" = 16, "50% coverage" = 0)
  hzt  <- if (hz == 0L) "Same-week (0-day)" else if (hz == 7L) "1-week-prior (7-day)" else sprintf("%d-day", hz)
  p <- ggplot(long, aes(scale_factor, value, colour = series, shape = series)) +
    # The adopted setting is solid black, so it cannot be mistaken for the grey dashed targets.
    geom_vline(data = adv, aes(xintercept = xa), colour = "black", linewidth = 0.6,
               inherit.aes = FALSE) +
    geom_hline(data = nom, aes(yintercept = y), colour = "grey65",
               linetype = "dashed", inherit.aes = FALSE) +
    geom_text(data = adt, aes(scale_factor, value, label = lab), inherit.aes = FALSE,
              colour = "black", vjust = 1.4, hjust = adj, size = 4.5) +
    geom_line(linewidth = 0.8) + geom_point(size = 2.6, stroke = 1) +
    scale_colour_manual(values = cols, name = NULL) +
    scale_shape_manual(values = shp, name = NULL) +
    scale_x_continuous(breaks = sort(unique(long$scale_factor))) +
    facet_grid(row ~ prop_delay, scales = "free_y", switch = "y",
               labeller = labeller(prop_delay = function(v) paste0("prop_delay = ", v))) +
    labs(x = "Scale factor", y = NULL) +
    .theme_cyc(base_size = 16) +
    theme(legend.position = "top", panel.grid.minor = element_blank(),
          strip.placement = "outside", strip.text.y.left = element_text(angle = 90))
  # sc$raw is scored by as-of date and has no week_ending, so the dates come from sw$wide.
  wd   <- as.data.table(sw$wide)[horizon == hz]
  if (!is.null(years)) wd <- wd[epiyear %in% years]
  we   <- range(as.Date(wd$week_ending))
  days <- if (!is.null(sw$rescored)) sw$rescored$eventual_days else sw$stamp$eventual_days
  title <- "Weighted interval score (WIS) and prediction interval coverage across parameter settings"
  caption <- sprintf(paste0(
    "%s horizon%s (diagnosis dates %s to %s; scored against cases reported within %d days of ",
    "diagnosis). Each panel is one prop_delay value, with the scale factor increasing left to ",
    "right; each point averages all in-season nowcasts for one setting. Top row: mean WIS (lower ",
    "is better) and its over-prediction component. Bottom row: 50%% and 80%% prediction ",
    "interval coverage against their targets (dashed). The adopted setting (scale factor %s, ",
    "prop_delay %s) is marked by the solid line."),
    hzt,
    if (!is.null(years)) sprintf(", in season %s", paste(range(years), collapse = "–")) else "",
    .us_date(we[1] - 6L), .us_date(we[2]), as.integer(days), adopted[1], adopted[2])
  list(plot = p, title = title, caption = caption)
}

# ---------------------------------------------------------------------------
# Numbers quoted in the brief (from the sweep), one row per number, labeled with its
# topic and statement. sw and sc are the selection sweep (provisional standard), and dt
# is the counts it was built from.
brief_numbers_sweep <- function(sw, sc, dt, cfg = CFG,
                                adopted = c(cfg$scale_factor, cfg$prop_delay)) {
  dt <- as.data.table(dt)
  out <- list()
  add <- function(topic, statement, value)
    out[[length(out) + 1L]] <<- data.table(topic = topic, statement = statement,
                                           value = as.character(value))
  pct <- function(x) sprintf("%.1f%%", x)
  fmt <- .us_date
  yrs <- cfg$train_years; md <- as.integer(cfg$max_delay)
  is_ad <- function(x) x$scale_factor == adopted[1] & x$prop_delay == adopted[2]

  # Selection at the same-week horizon (unrounded WIS).
  r  <- as.data.table(sc$raw)[epiyear %in% yrs & horizon == 0L]
  ws <- r[, .(wis = mean(wis)), by = .(scale_factor, prop_delay)]
  ws[, window := pmax(md + 1L, floor(prop_delay * scale_factor * md))]
  a  <- ws[is_ad(ws)]
  add("parameter selection", "range of delay windows (weeks)", sprintf("%.1f to %.1f", min(ws$window) / 7, max(ws$window) / 7))
  add("parameter selection", "adopted delay window", sprintf("%d days (%.1f weeks)", a$window, a$window / 7))
  # The adopted setting against every other setting. WIS does not follow window length
  # alone (total volume matters too), so neighbors by window length are not compared.
  lab <- function(x) sprintf("sf %s / pd %s (%.1f weeks)", x$scale_factor, x$prop_delay, x$window / 7)
  oth <- ws[!is_ad(ws)]
  tie <- oth[abs(wis - a$wis) < 0.005]
  add("parameter selection", "adopted WIS, same week", sprintf("%.3f", a$wis))
  add("parameter selection", "settings with WIS more than 0.005 below the adopted",
      if (nrow(oth[wis <= a$wis - 0.005])) paste(lab(oth[wis <= a$wis - 0.005]), collapse = "; ") else "none")
  add("parameter selection", "settings within 0.005 of the adopted WIS",
      if (nrow(tie)) paste(lab(tie), collapse = "; ") else "none")
  nx <- oth[wis >= a$wis + 0.005][order(wis)][1]
  if (nrow(nx) && !is.na(nx$wis))
    add("parameter selection", "next-lowest WIS above the adopted: gap and setting",
        sprintf("+%.3f, %s", nx$wis - a$wis, lab(nx)))
  t0 <- sweep_table(sw, sc, years = yrs, hz = 0L)
  add("parameter selection", "adopted 80% coverage, same week", pct(t0[is_ad(t0), cov80]))
  if (nrow(tie)) {
    tc <- merge(t0, tie[, .(scale_factor, prop_delay)], by = c("scale_factor", "prop_delay"))
    add("parameter selection", "80% coverage of the settings within 0.005, same week",
        paste(sprintf("sf %s / pd %s: %s", tc$scale_factor, tc$prop_delay, pct(tc$cov80)), collapse = "; "))
  }
  # Scores only dates with the full training history of the largest setting.
  cut <- min(dt$reference_date) + (max(ws$scale_factor) + 1L) * md + 7L * length(.cyc_horizons(cfg))
  rc  <- r[asof >= cut]
  wc  <- rc[, .(wis = mean(wis)), by = .(scale_factor, prop_delay)]
  add("parameter selection", "full-history comparison: dates", sprintf("%s to %s", fmt(min(rc$asof)), fmt(max(rc$asof))))
  add("parameter selection", "full-history comparison: adopted WIS above the lowest",
      sprintf("%.2f%%", 100 * (wc[is_ad(wc), wis] / min(wc$wis) - 1)))

  # Dates no setting could nowcast, and the same-day reports around them.
  f <- as.data.table(sw$fails)
  if (nrow(f)) {
    nset <- nrow(ws)
    allf <- f[, .N, by = asof][N == nset][order(asof)]
    allf[, yr := .mmwr_year(.win_wed(asof))]
    sd <- sort(unique(dt[report_date == reference_date & count > 0, reference_date]))
    for (y in unique(allf$yr)) {
      d <- allf[yr == y, asof]
      add("dates with no nowcast", sprintf("%d: dates with no nowcast for any setting", y),
          sprintf("%s to %s (%d days)", fmt(min(d)), fmt(max(d)), length(d)))
      add("dates with no nowcast", sprintf("%d: last same-day report before, first on or after", y),
          sprintf("%s; %s", fmt(max(sd[sd < min(d)])), fmt(min(sd[sd >= min(d)]))))
    }
  }

  # The same sweep scored at the final standard.
  s30 <- suppressMessages(rescore_sweep_standard(sw, dt, cfg, standard = "final"))
  c30 <- score_sweep(s30, allow_stale = TRUE)
  add("post-season check", "7-day windows whose total changes at the final standard",
      sprintf("%d of %d", s30$rescored$n_weeks_changed, uniqueN(as.data.table(sw$wide)$week_ending)))
  w30 <- as.data.table(c30$raw)[epiyear %in% yrs & horizon == 0L,
                                .(wis = mean(wis)), by = .(scale_factor, prop_delay)][order(wis)]
  add("post-season check", "lowest WIS at the final standard", sprintf("sf %s / pd %s", w30$scale_factor[1], w30$prop_delay[1]))
  # The same comparison as for the selection: the adopted setting against every other.
  w30[, window := pmax(md + 1L, floor(prop_delay * scale_factor * md))]
  a30 <- w30[is_ad(w30)]; o30 <- w30[!is_ad(w30)]
  add("post-season check", "final standard: adopted WIS, same week", sprintf("%.3f", a30$wis))
  add("post-season check", "final standard: settings with WIS more than 0.005 below the adopted",
      if (nrow(o30[wis <= a30$wis - 0.005])) paste(lab(o30[wis <= a30$wis - 0.005]), collapse = "; ") else "none")
  add("post-season check", "final standard: settings within 0.005 of the adopted WIS",
      if (nrow(o30[abs(wis - a30$wis) < 0.005])) paste(lab(o30[abs(wis - a30$wis) < 0.005]), collapse = "; ") else "none")
  n30 <- o30[wis >= a30$wis + 0.005][order(wis)][1]
  if (nrow(n30) && !is.na(n30$wis))
    add("post-season check", "final standard: next-lowest WIS above the adopted: gap and setting",
        sprintf("+%.3f, %s", n30$wis - a30$wis, lab(n30)))
  t7 <- sweep_table(s30, c30, years = yrs, hz = 7L)
  add("post-season check", "adopted 80% coverage, 1 week prior, final standard", pct(t7[is_ad(t7), cov80]))
  rbindlist(out)
}

# ===========================================================================
# RUN  -- first run cyc_nowcast.R (at least through Step 1, which loads the data),
# then everything above once, then these steps one at a time.
# ===========================================================================
if (!exists("dt_cyc"))
  stop("No case data loaded: run cyc_nowcast.R first (at least through Step 1).")

## ---- Step 1: the grid ------------------------------------------------------
spec20 <- expand.grid(scale_factor = c(2, 3, 4, 5, 6),
                      prop_delay   = c(0.4, 0.5, 0.6, 0.7))
pl <- plan_sweep(dt_cyc, CFG, spec_grid = spec20)
pl$n_asof; pl$n_cells; pl$n_distinct   # dates per setting, cells, models

## ---- Step 2: run the sweep, or load the saved one -----------------------------
# Training seasons only (CFG$train_years), scored at the provisional standard (22 days).
# Draws for each as-of date are seeded from CFG$seed, so a re-run reproduces the saved
# sweep. A run can take several hours, so we recommend running it overnight.
sweep_file <- "sweep_grid_draws.rds"
if (file.exists(sweep_file)) {
  sw_grid <- readRDS(sweep_file)
} else {
  sw_grid <- sweep_scale(dt_cyc, CFG, spec_grid = spec20)
  saveRDS(sw_grid, sweep_file)
}

## ---- Step 3: score -------------------------------------------------------------
# Stops if the saved sweep was built by different code, or if the table scoringutils
# scores does not match the sweep.
sc_grid <- score_sweep(sw_grid)

## ---- Step 4: parameter-selection figure ------------------------------------
fig_select <- plot_param_select(sw_grid, sc_grid, years = CFG$train_years, hz = 0L)
fig_select$plot
print_caption(fig_select)
# ggplot2::ggsave("cyc_parameter_selection.png", fig_select$plot, width = 11, height = 6.5, dpi = 130)

## ---- Step 5: settings table ------------------------------------------------
tab_settings <- sweep_table(sw_grid, sc_grid, years = CFG$train_years, hz = 0L)
print(tab_settings)

## ---- Step 6: numbers quoted in the brief ------------------------------------
bn_sweep <- brief_numbers_sweep(sw_grid, sc_grid, dt_cyc, CFG)
print(bn_sweep, nrows = 100)
