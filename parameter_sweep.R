# =============================================================================
# To help choose scale_factor and prop_delay, this script compares 20 combinations of
# them on the past seasons.
#
# Uses the settings, functions, and data loaded by nowcast.R. Run that file first.
# =============================================================================

if (!exists("CFG") || !exists(".cyc_asof_draws"))
  stop("Run nowcast.R first. This script uses its settings and functions.")
suppressWarnings(suppressMessages(library(scoringutils)))

# Functions that build a sweep. The sweep records a fingerprint of these functions, and
# score_sweep() stops if any of them was edited after the sweep was built. score_sweep() is
# left out because it only reads the sweep, and including it would mark saved sweeps out of
# date after every scoring edit.
.SWEEP_FNS <- c("sweep_scale", ".sweep_asofs",
                ".cyc_asof_draws", ".with_seed", ".cyc_extract_horizons", ".cyc_full_triangle",
                ".cyc_snapshot", ".cyc_reported", ".trim_to_recent", ".hist_rows", ".model_triangle", ".cyc_eventual",
                ".in_season_date", ".in_months", ".season_of", ".season_of_date", ".season_boundary",
                ".record_start", ".record_end", ".reports_end")

.sweep_fingerprint <- function() .history_fingerprint(.SWEEP_FNS, env = globalenv())

# ---------------------------------------------------------------------------
# The as-of dates for the sweep. Each is in season (CFG$season_months), in one of the
# seasons in `years` (by default the past seasons), no later than record_end, and at least
# max_delay days before the last report date. Used by sweep_scale() and plan_sweep().
#
# The sweep runs every setting on the same dates, starting at the beginning of the
# record, where the larger settings have less past data than they specify. The evaluation
# starts later, once the adopted setting has all its past data. The two start on
# different dates in the first season only.
.sweep_asofs <- function(rt, cfg, years = cfg$past_years) {
  rn <- as.Date(rownames(rt))
  latest <- max(rn)                # the triangle's rows run to the latest report
  rn <- rn[.in_season_date(rn, cfg)]
  rn <- rn[rn <= .record_end(cfg, latest) & rn <= .reports_end(cfg, latest) - cfg$max_delay]
  if (!is.null(years)) rn <- rn[.season_of_date(rn, cfg) %in% years]
  if (!length(rn))
    stop("No date in the data falls in the past seasons (CFG$past_years) and season ",
         "months (CFG$season_months) with at least max_delay days of later reports. Check ",
         "those settings against the dates in the data.")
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

# Counts the as-of dates, the settings, and the distinct models in a grid. Each setting
# splits its past diagnosis dates (scale_factor * max_delay) into the delay window (at
# least max_delay + 1 dates) and the remaining dates, each adding one retrospective
# nowcast. Two settings with the same split are the same model. sweep_scale() still runs
# every setting.
plan_sweep <- function(dt, cfg = CFG, spec_grid, years = cfg$past_years) {
  md <- as.integer(cfg$max_delay)
  g  <- .check_grid(spec_grid)
  n_delay <- .delay_window(g$scale_factor, g$prop_delay, md)
  rest    <- round(g$scale_factor * md) - n_delay
  list(n_asof = length(.sweep_asofs(.cyc_full_triangle(dt, cfg), cfg, years = years)),
       n_settings = nrow(g), n_distinct = uniqueN(paste(n_delay, rest)))
}

# The data, grid, seasons, and settings that build a sweep. .check_saved_sweep() compares
# a saved sweep's record with the current data, grid, seasons, and settings.
.sweep_key <- function(dt, cfg, spec_grid, years = cfg$past_years, draws = cfg$draws) {
  latest <- max(as.data.table(dt)$report_date)
  list(data_fingerprint = .data_fingerprint(dt), grid = .check_grid(spec_grid),
       years = as.integer(years), max_delay = as.integer(cfg$max_delay),
       season_months = as.integer(cfg$season_months),
       record_start = .record_start(cfg, min(as.data.table(dt)$reference_date)),
       record_end = .record_end(cfg, latest), reports_through = .reports_end(cfg, latest),
       seed = if (is.null(cfg$seed)) NULL else as.integer(cfg$seed),
       draws = as.integer(draws), pi_levels = .pi_levels(cfg))
}

# Stops if a saved sweep was built from other data, a different grid, or other settings.
# A sweep takes hours, and the user decides when to re-run it.
.check_saved_sweep <- function(sw, dt, cfg, spec_grid, file = "parameter_sweep.rds") {
  saved <- sw$stamp$key
  key <- .sweep_key(dt, cfg, spec_grid)
  changed <- names(key)[!vapply(names(key), function(k)
    isTRUE(all.equal(saved[[k]], key[[k]], check.attributes = FALSE)), logical(1))]
  if (length(changed))
    stop(file, " was built from different ",
         .and_list(sub("^data_fingerprint$", "data", changed)),
         ". Move or delete the file, then run this step again to re-run the sweep.")
  invisible(TRUE)
}

# Runs every setting in spec_grid on every as-of date from .sweep_asofs(). Results pool
# all seven run days. Weeks without an eventual total are dropped.
sweep_scale <- function(dt, cfg = CFG, spec_grid, years = cfg$past_years,
                        draws = cfg$draws) {
  rt <- .cyc_full_triangle(dt, cfg)
  asofs <- .sweep_asofs(rt, cfg, years = years)
  # Reported counts depend on the as-of date alone and are counted once per date.
  reps <- lapply(asofs, function(a) .cyc_reported(rt, as.Date(a, origin = "1970-01-01")))
  names(reps) <- as.character(as.Date(asofs, origin = "1970-01-01"))

  # Eventual totals include reports within max_delay, which is what was known when the
  # parameters were chosen.
  eventual <- .cyc_eventual(dt, cfg, cfg$max_delay)
  qcols <- .wis_col(.WIS_PROBS)

  grid <- .check_grid(spec_grid)
  scale_factors <- sort(unique(grid$scale_factor))
  prop_delays   <- sort(unique(grid$prop_delay))
  message(nrow(grid), " settings (scale_factor ", paste(scale_factors, collapse = ", "),
          " and prop_delay ", paste(prop_delays, collapse = ", "), "), ",
          length(asofs), " as-of dates each.")

  out <- list(); fails <- list()
  for (.i in seq_len(nrow(grid))) {
    sf <- grid$scale_factor[.i]; pd <- grid$prop_delay[.i]
    csf <- modifyList(cfg, list(scale_factor = sf, prop_delay = pd, draws = draws))
    for (a in asofs) {
      a <- as.Date(a, origin = "1970-01-01")
      # The package warns each time it leaves out retrospective nowcasts, and the sweep
      # silences only that warning. The evaluation reports the retrospective nowcasts used
      # for the adopted setting.
      dd <- withCallingHandlers(
        .cyc_asof_draws(dt, csf, a, rt_full = rt),   # uses this setting's past data
        warning = function(w)
          if (grepl("retrospective nowcast times", conditionMessage(w)))
            invokeRestart("muffleWarning"))
      if (is.null(dd)) {
        fails[[length(fails) + 1L]] <-
          data.table(scale_factor = sf, prop_delay = pd, asof = a,
                     msg = .why_no_nowcast(dt, csf, a, rt_full = rt))
        next
      }
      hh <- tryCatch(.cyc_extract_horizons(dd, reps[[as.character(a)]], csf, a), error = function(e) e)
      if (inherits(hh, "error") || is.null(hh) || !nrow(hh)) {
        fails[[length(fails) + 1L]] <- data.table(
          scale_factor = sf, prop_delay = pd, asof = a,
          msg = if (inherits(hh, "error")) conditionMessage(hh) else "no rows")
        next
      }
      hh[, `:=`(scale_factor = sf, prop_delay = pd, asof = a)]
      out[[length(out) + 1L]] <- hh
    }
    message("scale_factor ", sf, " done")
  }
  if (!length(out)) stop("Every setting failed on every as-of date. Run nowcast.R Step 2 to ",
                         "see the error for one date.")
  fails <- if (length(fails)) rbindlist(fails) else NULL
  h <- rbindlist(out)
  h <- merge(h, eventual, by = "week_ending")          # keeps weeks with a known eventual total
  h <- h[.in_season_date(week_ending, cfg)]            # in-season periods, as in the evaluation
  if (!nrow(h)) stop("No swept week has an eventual total yet. The data need reports at least ",
                     "max_delay days past the as-of dates.")

  # The season of each week, for scoring seasons separately or pooled.
  h[, epiyear := .season_of(week_ending, cfg)]

  # One row per quantile, with scoringutils 2.x column names. scoringutils calls the
  # eventual total "observed".
  long <- melt(h, id.vars = c("scale_factor", "prop_delay", "epiyear", "asof", "horizon", "eventual"),
               measure.vars = qcols, variable.name = "qcol", value.name = "predicted")
  long[, `:=`(quantile_level = .WIS_PROBS[match(as.character(qcol), qcols)], qcol = NULL)]
  setnames(long, "eventual", "observed")

  # Records the code, data, and settings that built the sweep, which .check_saved_sweep()
  # and score_sweep() check.
  stamp <- list(fingerprint = .sweep_fingerprint(), built = Sys.time(),
                key = .sweep_key(dt, cfg, spec_grid, years, draws))

  list(stamp = stamp, long = long[], wide = h[], fails = fails)
}

# Keeps the rows for as-of dates on which every setting made a nowcast, which compares all
# settings on the same dates. Like the scoring functions, .sweep_common() is outside
# .SWEEP_FNS, and editing the function keeps a saved sweep valid.
.sweep_common <- function(x, sw) {
  x <- as.data.table(x)
  n_settings <- nrow(sw$stamp$key$grid)
  ok <- x[, .(n = uniqueN(paste(scale_factor, prop_delay))), by = asof][n == n_settings, asof]
  x[asof %in% ok]
}

# Prediction interval coverage for each setting at horizon hz, pooled over the seasons in
# `years`, from the prediction interval bounds the sweep stored at CFG$pi_levels.
# common_dates = TRUE uses only the as-of dates on which every setting made a nowcast, as
# score_sweep() does by default.
.sweep_coverage <- function(sw, years = NULL, hz = 0L, common_dates = TRUE) {
  w <- if (isTRUE(common_dates)) .sweep_common(sw$wide, sw) else as.data.table(sw$wide)
  w <- w[horizon == hz]
  if (!is.null(years)) w <- w[epiyear %in% years]
  w[, .(cov_in  = 100 * mean(eventual >= lo_in  & eventual <= hi_in),
        cov_out = 100 * mean(eventual >= lo_out & eventual <= hi_out)),
    by = .(scale_factor, prop_delay)]
}

# ---------------------------------------------------------------------------
# Checks that sw$long (the table scoringutils scores) is an exact reshape of sw$wide.
# Every quantile must be on its own row with the right level, and every row's observed
# value must equal its eventual total. Levels are read from the column names, separately
# from the lookup sweep_scale() used, which makes a mislabeled level fail here. Stops on
# any mismatch.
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
    stop(nrow(bad), " of ", nrow(m), " quantile rows differ between sw$long and sw$wide, ",
         "first at scale_factor ", bad$scale_factor[1], ", prop_delay ", bad$prop_delay[1],
         ", asof ", bad$asof[1], ", horizon ", bad$horizon[1], ", level ", bad$q1000[1] / 1000,
         ". Scores from this sweep cannot be trusted.")
  invisible(TRUE)
}

# WIS of every nowcast in the sweep (sc$raw), from scoringutils, after checking that the
# table scoringutils scores matches the sweep. Coverage comes from .sweep_coverage(), because
# scoringutils defaults to 50% and 90% and this project uses CFG$pi_levels (50% and 80%).
# common_dates = TRUE scores every setting on the as-of dates on which every setting made a
# nowcast. FALSE scores each setting on every date it made a nowcast, for the sensitivity
# rows in summary_numbers_sweep().
score_sweep <- function(sw, allow_stale = FALSE, common_dates = TRUE) {
  d <- as.data.table(sw$long)

  # Stops if a function that builds the sweep (.SWEEP_FNS) was edited after sw was built.
  if (!isTRUE(allow_stale) && !identical(sw$stamp$fingerprint, .sweep_fingerprint()))
    stop("A function that builds the sweep (.SWEEP_FNS) was edited after sw was built ",
         "(", format(sw$stamp$built, "%Y-%m-%d %H:%M"), "). Rebuild sw, or ",
         "pass allow_stale = TRUE if the edit leaves the results unchanged. ",
         "The fingerprint covers code and ignores comments.")
  .check_long_matches_wide(sw)

  # With common_dates, every setting is scored on the same as-of dates.
  if (isTRUE(common_dates)) d <- .sweep_common(d, sw)
  dropped <- sort(as.Date(setdiff(unique(as.Date(sw$long$asof)), unique(as.Date(d$asof))), origin = "1970-01-01"))
  if (length(dropped))
    message(length(dropped), " as-of dates are left out of the comparison because at least one ",
            "setting made no nowcast on those dates (", .and_list(.date_runs(dropped)), ").")

  # One forecast per setting, as-of date, and horizon. epiyear is kept for scoring by season.
  fc <- as_forecast_quantile(
          d, forecast_unit = c("scale_factor", "prop_delay", "epiyear", "asof", "horizon"),
          observed = "observed", predicted = "predicted",
          quantile_level = "quantile_level")
  list(raw = as.data.table(score(fc)), common_dates = isTRUE(common_dates), dropped = dropped)
}

# ---------------------------------------------------------------------------
# Settings table. For each setting, mean WIS and its parts and prediction interval
# coverage, pooled over the seasons in `years` at horizon `hz`. labels = TRUE gives the
# column names for the report (Table S1).
sweep_table <- function(sw, sc, years = NULL, hz = 0L, labels = FALSE) {
  raw <- as.data.table(sc$raw)
  if (!is.null(years)) raw <- raw[epiyear %in% years]
  comp <- raw[horizon == hz,
              .(wis = round(mean(wis), 2), over = round(mean(overprediction), 2),
                under = round(mean(underprediction), 2), disp = round(mean(dispersion), 2)),
              by = .(scale_factor, prop_delay)]
  # Coverage uses the same as-of dates as the scores in sc.
  cov <- .sweep_coverage(sw, years, hz, sc$common_dates)[
           , .(scale_factor, prop_delay, cov_in = round(cov_in, 1), cov_out = round(cov_out, 1))]
  out <- merge(comp, cov, by = c("scale_factor", "prop_delay"))
  setorder(out, scale_factor, prop_delay)
  if (isTRUE(labels))
    setnames(out, c("Scale factor", "prop_delay", "Mean WIS", "Over-prediction", "Under-prediction",
                    "Dispersion", sprintf("%d%% PI coverage (%%)", .pi_pct(.pi_levels(CFG)))))
  out[]
}

# Caption sentences naming the as-of dates the sweep scored, for the parameter-selection figure and the settings table.
# Dates with no nowcast for any setting come first, with the reason recorded. Then come
# the dates when only some settings had no nowcast, naming those settings and the reason,
# and last the early dates when the largest settings had less past data than they specify.
sweep_scope_text <- function(sw, years = sw$stamp$key$years, cfg = CFG) {
  w    <- as.data.table(sw$wide)
  f    <- if (is.null(sw$fails)) data.table(asof = as.Date(character())) else as.data.table(sw$fails)
  grid <- as.data.table(sw$stamp$key$grid)
  nset <- nrow(grid)
  sm   <- sw$stamp$key$season_months
  if (!length(sm)) sm <- NULL                       # no season
  asof_all <- sort(unique(c(as.Date(w$asof), as.Date(f$asof))))
  allf <- if (nrow(f)) f[, .(n = uniqueN(paste(scale_factor, prop_delay)), reason = msg[1]), by = asof][n == nset]
          else data.table(asof = as.Date(character()), reason = character())
  have <- asof_all[!asof_all %in% allf$asof]
  # The sweep's eventual totals include reports within max_delay days.
  md   <- as.integer(sw$stamp$key$max_delay)
  out  <- .scope_sentence(years, .asof_gaps(have, years, sm, allf[, .(asof, reason)]), min(have), cfg, sm,
                          md, delay_days = max(.delay_window(grid$scale_factor, grid$prop_delay, md)))
  # Dates when only some settings had no nowcast, in runs of consecutive dates with the
  # same settings and reason. Settings that share a scale factor or a prop_delay are named,
  # and others are counted.
  name_sets <- function(s, p) {
    s <- sort(unique(s)); p <- sort(unique(p))
    or <- function(x) if (length(x) < 3L) paste(x, collapse = " or ") else paste0(paste(x[-length(x)], collapse = ", "), ", or ", x[length(x)])
    if (length(s) == 1L) sprintf("scale factor %s and prop_delay %s", s, or(p))
    else if (length(p) == 1L) sprintf("prop_delay %s and scale factor %s", p, or(s))
    else NA_character_
  }
  some <- if (nrow(f)) f[!asof %in% allf$asof][order(scale_factor, prop_delay)][
            , .(key = paste(scale_factor, prop_delay, collapse = "|"), n = .N, reason = msg[1],
                window = max(.delay_window(scale_factor, prop_delay, md)),
                sets = name_sets(scale_factor, prop_delay)),
            by = asof][order(asof)]
          else data.table()
  if (nrow(some)) {
    some[, run := cumsum(c(TRUE, diff(as.integer(asof)) != 1L | key[-1] != key[-.N] | reason[-1] != reason[-.N]))]
    for (r in split(some, by = "run")) {
      why <- .gap_reason(r$reason[1], cfg, min(have), r$window[1],
                         short = any(grepl("reporting delay", allf$reason, fixed = TRUE)))
      out <- paste(out, sprintf("No nowcast could be made for %s, with %s%s.", .us_range(min(r$asof), max(r$asof)),
                                if (!is.na(r$sets[1])) r$sets[1] else sprintf("%d of the %d settings", r$n[1], nset),
                                if (startsWith(why, "(")) paste0(" ", why) else if (nzchar(why)) paste0(", ", why) else ""))
    }
    out <- paste(out, "All settings are compared on the same as-of dates, which leaves those dates out for every setting.")
  }
  # Early dates when the largest settings had less past data than they require.
  rs <- sw$stamp$key$record_start
  if (!is.null(rs)) {
    sfs  <- sort(unique(grid$scale_factor))
    full <- vapply(sfs, function(s) as.numeric(as.Date(rs) + ceiling(s * md) - 1L), numeric(1))
    short <- sfs[full > as.numeric(min(have))]
    if (length(short))
      out <- paste(out, sprintf(paste("Until %s, the settings with scale factor %s used less past data",
                                      "than they specify, because the data begin %s."),
                                .us_date(as.Date(max(full), origin = "1970-01-01") - 1L), .and_list(short), .us_date(as.Date(rs))))
  }
  out
}

# Parameter-selection figure, with one panel per prop_delay and scale_factor on the
# x-axis. The top row shows mean WIS and its over-prediction part. The bottom row shows
# coverage at CFG$pi_levels against dashed target lines. The adopted setting is marked.
# `hz` is the horizon in days.
plot_param_select <- function(sw, sc, years = NULL, hz = 0L,
                              adopted = c(CFG$scale_factor, CFG$prop_delay)) {
  raw <- as.data.table(sc$raw)
  if (!is.null(years)) raw <- raw[epiyear %in% years]
  raw <- raw[horizon == hz]
  if (!nrow(raw)) { message("No rows for hz = ", hz, "."); return(invisible(NULL)) }
  sco <- raw[, .(WIS = mean(wis), Overprediction = mean(overprediction)),
             by = .(scale_factor, prop_delay)]
  cov <- .sweep_coverage(sw, years, hz, sc$common_dates)[, .(scale_factor, prop_delay, cov_out, cov_in)]
  pp  <- .pi_pct(.pi_levels(CFG))
  cl  <- sprintf("%d%% coverage", rev(pp))   # outer, then inner
  rlv <- c("Mean WIS and\nover-prediction\n(cases)", "Prediction\ninterval\ncoverage (%)")
  L1 <- melt(sco, id.vars = c("scale_factor", "prop_delay"),
             measure.vars = c("WIS", "Overprediction"),
             variable.name = "series", value.name = "value")[, row := rlv[1]]
  L2 <- melt(cov, id.vars = c("scale_factor", "prop_delay"),
             measure.vars = c("cov_out", "cov_in"),
             variable.name = "series", value.name = "value")[, row := rlv[2]]
  long <- rbind(L1, L2)
  long[, row := factor(row, levels = rlv)]
  long[, series := factor(series, levels = c("WIS", "Overprediction", "cov_out", "cov_in"),
        labels = c("Mean WIS", "Over-prediction", cl))]
  nom  <- data.frame(row = factor(rlv[2], levels = rlv), y = pp)
  adv  <- data.frame(prop_delay = adopted[2], xa = adopted[1])
  adt  <- data.frame(prop_delay = adopted[2], row = factor(rlv[1], levels = rlv),
                     scale_factor = adopted[1], value = Inf, lab = "adopted")
  # "adopted" sits inside the panel top, on whichever side of its line has more room.
  sx   <- range(long$scale_factor)
  adj  <- if (adopted[1] > mean(sx)) 1.08 else -0.08
  # Over-prediction is in the same red as the WIS figure, and Mean WIS, the total, is black.
  cols <- setNames(c("black", "#e34948", "#1baf7a", "#eb6834"), c("Mean WIS", "Over-prediction", cl))
  shp  <- setNames(c(16, 2, 16, 0), c("Mean WIS", "Over-prediction", cl))
  p <- ggplot(long, aes(scale_factor, value, colour = series, shape = series)) +
    # The adopted setting is solid black, distinct from the gray dashed targets.
    geom_vline(data = adv, aes(xintercept = xa), colour = "black", linewidth = 0.6,
               inherit.aes = FALSE) +
    geom_hline(data = nom, aes(yintercept = y), colour = "grey65",
               linetype = "dashed", inherit.aes = FALSE) +
    geom_text(data = adt, aes(scale_factor, value, label = lab), inherit.aes = FALSE,
              colour = "black", vjust = 1.4, hjust = adj, size = .label_size()) +
    geom_line(linewidth = 0.8) + geom_point(size = 1.8, stroke = 0.8) +
    scale_colour_manual(values = cols, name = NULL) +
    scale_shape_manual(values = shp, name = NULL) +
    scale_x_continuous(breaks = sort(unique(long$scale_factor))) +
    facet_grid(row ~ prop_delay, scales = "free_y", switch = "y",
               labeller = labeller(prop_delay = function(v) paste0("prop_delay = ", v))) +
    labs(x = "Scale factor", y = NULL) +
    .theme_cyc() +
    # The legend fits on one line when centered on the whole figure, with tight spacing.
    theme(legend.position = "top", legend.location = "plot",
          legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(4, "pt"),
          legend.key.width = unit(14, "pt"), legend.key.spacing.x = unit(6, "pt"),
          panel.grid.minor = element_blank(),
          strip.placement = "outside", strip.text.y.left = element_text(angle = 90))
  title <- paste0("Weighted interval score (WIS) and prediction interval coverage across parameter settings, ",
                  .seasons_label(raw$epiyear, CFG))
  # What the figure shows comes first, then the dates it covers and their exceptions.
  caption <- sprintf(paste0(
    "Each panel is one prop_delay value, with the scale factor increasing from left to right. ",
    "Each point averages one setting's in-season nowcasts at the %s horizon. The top row ",
    "shows mean WIS (lower is better) and its over-prediction component. The bottom row shows ",
    "%d%% and %d%% prediction interval coverage against their targets (dashed). The solid line ",
    "marks the adopted setting (scale factor %s, prop_delay %s). %s"),
    .horizon_adj(hz), pp[1], pp[2], adopted[1], adopted[2],
    sweep_scope_text(sw, if (is.null(years)) sw$stamp$key$years else years))
  list(plot = p, title = title, caption = caption)
}

# ---------------------------------------------------------------------------
# Summary numbers from the sweep (those the manuscript quotes), one row per number,
# labeled with its topic and statement. sw and sc are the selection sweep (provisional
# standard), sc_all is sw scored on every date each setting made a nowcast (for the
# sensitivity rows), and dt is the counts used to build sw.
summary_numbers_sweep <- function(sw, sc, sc_all, dt, cfg = CFG,
                                adopted = c(cfg$scale_factor, cfg$prop_delay)) {
  dt <- as.data.table(dt)
  out <- list()
  add <- function(topic, statement, value)
    out[[length(out) + 1L]] <<- data.table(topic = topic, statement = statement,
                                           value = as.character(value))
  pct <- function(x) sprintf("%.1f%%", x)
  fmt <- .us_date
  yrs <- cfg$past_years; md <- as.integer(cfg$max_delay)
  is_ad <- function(x) x$scale_factor == adopted[1] & x$prop_delay == adopted[2]
  po <- .pi_pct(.pi_levels(cfg))[2]   # the outer prediction interval level

  # Selection at the same-week horizon (unrounded WIS).
  r  <- as.data.table(sc$raw)[epiyear %in% yrs & horizon == 0L]
  ws <- r[, .(wis = mean(wis)), by = .(scale_factor, prop_delay)]
  ws[, window := .delay_window(scale_factor, prop_delay, md)]
  a  <- ws[is_ad(ws)]
  add("parameter selection", "range of delay windows (weeks)", sprintf("%.1f to %.1f", min(ws$window) / 7, max(ws$window) / 7))
  add("parameter selection", "adopted delay window", sprintf("%d days (%.1f weeks)", a$window, a$window / 7))
  # The adopted setting against every other setting.
  lab <- function(x) sprintf("sf %s / pd %s (%.1f weeks)", x$scale_factor, x$prop_delay, x$window / 7)
  oth <- ws[!is_ad(ws)]
  tie <- oth[abs(wis - a$wis) < 0.005]
  # Rounded as in sweep_table(), which makes the quoted WIS match tab_settings. Rounding a
  # three-decimal value again can be off by 0.01.
  add("parameter selection", "adopted WIS, same week", sprintf("%.2f", round(a$wis, 2)))
  add("parameter selection", "settings with WIS more than 0.005 below the adopted",
      if (nrow(oth[wis <= a$wis - 0.005])) paste(lab(oth[wis <= a$wis - 0.005]), collapse = "; ") else "none")
  add("parameter selection", "settings within 0.005 of the adopted WIS",
      if (nrow(tie)) paste(lab(tie), collapse = "; ") else "none")
  nx <- oth[wis >= a$wis + 0.005][order(wis)][1]
  if (nrow(nx) && !is.na(nx$wis))
    add("parameter selection", "next-lowest WIS above the adopted: gap and setting",
        sprintf("+%.3f, %s", nx$wis - a$wis, lab(nx)))
  t0 <- sweep_table(sw, sc, years = yrs, hz = 0L)
  add("parameter selection", sprintf("adopted %d%% coverage, same week", po), pct(t0[is_ad(t0), cov_out]))
  if (nrow(tie)) {
    tc <- merge(t0, tie[, .(scale_factor, prop_delay)], by = c("scale_factor", "prop_delay"))
    add("parameter selection", sprintf("%d%% coverage of the settings within 0.005, same week", po),
        paste(sprintf("sf %s / pd %s: %s", tc$scale_factor, tc$prop_delay, pct(tc$cov_out)), collapse = "; "))
  }
  # Scores only dates with the amount of past data the largest setting requires.
  cut <- .first_full_asof(dt, modifyList(cfg, list(scale_factor = max(ws$scale_factor))))
  rc  <- r[asof >= cut]
  wc  <- rc[, .(wis = mean(wis)), by = .(scale_factor, prop_delay)]
  add("parameter selection", "full-history comparison: dates", sprintf("%s to %s", fmt(min(rc$asof)), fmt(max(rc$asof))))
  add("parameter selection", "full-history comparison: adopted WIS above the lowest",
      sprintf("%.2f%%", 100 * (wc[is_ad(wc), wis] / min(wc$wis) - 1)))

  # The sensitivity check scores each setting on every date it made a nowcast (sc_all,
  # from score_sweep(common_dates = FALSE)) and compares it with the main comparison.
  st <- "sensitivity, every date"
  dr <- sc$dropped
  add(st, "as-of dates left out of the main comparison",
      if (!length(dr)) "none" else sprintf("%d (%s)", length(dr), .and_list(.date_runs(dr))))
  wa <- as.data.table(sc_all$raw)[epiyear %in% yrs & horizon == 0L, .(wis_all = mean(wis)), by = .(scale_factor, prop_delay)]
  cmp <- merge(ws, wa, by = c("scale_factor", "prop_delay"))
  cmp[, `:=`(rank = frank(wis, ties.method = "min"), rank_all = frank(wis_all, ties.method = "min"))]
  ca <- cmp[is_ad(cmp)]
  add(st, "adopted WIS, same week", sprintf("%.2f (main comparison %.2f)", round(ca$wis_all, 2), round(ca$wis, 2)))
  ta <- sweep_table(sw, sc_all, years = yrs, hz = 0L)
  add(st, sprintf("adopted %d%% coverage, same week", po),
      sprintf("%s (main comparison %s)", pct(ta[is_ad(ta), cov_out]), pct(t0[is_ad(t0), cov_out])))
  add(st, "adopted rank by WIS", sprintf("%d of %d (main comparison %d)", ca$rank_all, nrow(cmp), ca$rank))
  ch <- cmp[rank != rank_all][order(rank)]
  add(st, "settings whose rank changes",
      if (nrow(ch)) paste(sprintf("%s: %d to %d", lab(ch), ch$rank, ch$rank_all), collapse = "; ") else "none")
  mx <- cmp[which.max(abs(wis_all - wis))]
  add(st, "largest change in a setting's WIS", sprintf("%+.3f, %s", mx$wis_all - mx$wis, lab(mx)))

  # Dates no setting could nowcast, and the same-day reports around them.
  f <- as.data.table(sw$fails)
  if (nrow(f)) {
    allf <- f[, .N, by = asof][N == nrow(sw$stamp$key$grid)][order(asof)]
    allf[, yr := .season_of(asof, cfg)]
    sd <- sort(unique(dt[report_date == reference_date & count > 0, reference_date]))
    for (y in unique(allf$yr)) {
      d <- allf[yr == y, asof]
      add("dates with no nowcast", sprintf("%s: dates with no nowcast for any setting", .season_label(y, cfg)),
          sprintf("%s (%d days)", .us_range(min(d), max(d)), length(d)))
      add("dates with no nowcast", sprintf("%s: last same-day report before, first on or after", .season_label(y, cfg)),
          sprintf("%s; %s", fmt(max(sd[sd < min(d)])), fmt(min(sd[sd >= min(d)]))))
    }
    # Dates only some settings missed. Settings that missed the same dates for the same
    # reason share rows. The last same-day report before the dates checks the same-day
    # reason against the delay windows, and any other reason is given in full.
    sf <- f[!asof %in% allf$asof]
    if (nrow(sf)) {
      sf[, run := cumsum(c(TRUE, diff(as.integer(asof)) > 1L)), by = .(scale_factor, prop_delay)]
      runs <- sf[, .(from = min(asof), to = max(asof), msg = msg[1]), by = .(scale_factor, prop_delay, run)]
      runs[, window := .delay_window(scale_factor, prop_delay, md)]
      for (g in split(runs[order(from, scale_factor, prop_delay)], by = c("from", "to", "msg"))) {
        rng <- .us_range(g$from[1], g$to[1])
        add("dates with no nowcast", sprintf("%s: settings with no nowcast", rng),
            paste(sprintf("sf %s / pd %s (%d-day window)", g$scale_factor, g$prop_delay, g$window), collapse = "; "))
        if (grepl("needs to estimate the reporting delay", g$msg[1], fixed = TRUE))
          add("dates with no nowcast", sprintf("%s: last same-day report before", rng), fmt(max(sd[sd < g$from[1]])))
        else add("dates with no nowcast", sprintf("%s: reason", rng), g$msg[1])
      }
    }
  }
  rbindlist(out)
}

# ===========================================================================
# RUN  -- run everything above this line once, then run the steps below one at a time.
# Run once before the season to choose scale_factor and prop_delay. Lines starting with
# ## explain a step. To run an optional line, such as saving a figure, remove the # from
# its start.
# ===========================================================================
if (!exists("dt_cyc"))
  stop("No case data loaded. Run nowcast.R first, at least through Step 1.")

## ---- Step 1: the grid ------------------------------------------------------
## baselinenowcast's defaults are scale_factor 3 and prop_delay 0.5, and its vignettes
## ("Getting Started", "NSSP case study") advise tuning both to your data. This grid was
## used for the manuscript. Adjust the grid for your data.
spec20 <- expand.grid(scale_factor = c(2, 3, 4, 5, 6),
                      prop_delay   = c(0.4, 0.5, 0.6, 0.7))
pl <- plan_sweep(dt_cyc, CFG, spec_grid = spec20)
cat(pl$n_asof, "as-of dates for each of", pl$n_settings, "settings, which make", pl$n_distinct,
    "distinct models\n")

## ---- Step 2: run the sweep, or load the saved one -----------------------------
## Past seasons only (CFG$past_years), compared with eventual totals that include
## reports within max_delay days.
## Draws for each as-of date are seeded from CFG$seed, and a re-run reproduces the saved
## sweep. A run can take several hours. Run the sweep overnight.
sweep_file <- "parameter_sweep.rds"
if (file.exists(sweep_file)) {
  sw_grid <- readRDS(sweep_file)
  .check_saved_sweep(sw_grid, dt_cyc, CFG, spec20, file = sweep_file)
} else {
  sw_grid <- sweep_scale(dt_cyc, CFG, spec_grid = spec20)
  saveRDS(sw_grid, sweep_file)
}

## ---- Step 3: score -------------------------------------------------------------
## Stops if a function that builds the sweep was edited after the sweep was built, or if
## the table scoringutils scores differs from the sweep. Every setting is scored on the
## as-of dates on which every setting made a nowcast. sc_all, for a sensitivity check,
## scores each setting on every date it made a nowcast.
sc_grid <- score_sweep(sw_grid)
sc_all  <- score_sweep(sw_grid, common_dates = FALSE)

## ---- Step 4: parameter-selection figure ------------------------------------
fig_select <- plot_param_select(sw_grid, sc_grid, years = CFG$past_years, hz = 0L)
fig_select$plot
print_caption(fig_select)
# save_cyc_fig("parameter_selection.png", fig_select$plot, width = 6.5, height = 4.8)

## ---- Step 5: settings table ------------------------------------------------
## Choose a setting with a low Mean WIS whose PI coverage columns are each near the
## level in the column's name.
tab_settings <- sweep_table(sw_grid, sc_grid, years = CFG$past_years, hz = 0L, labels = TRUE)
print(tab_settings)
cat(strwrap(sweep_scope_text(sw_grid, CFG$past_years), 90), sep = "\n")   # for the table's caption
## The same table with each setting scored on every date it made a nowcast (sensitivity).
print(sweep_table(sw_grid, sc_all, years = CFG$past_years, hz = 0L, labels = TRUE))

## ---- Step 6: summary numbers ------------------------------------------------
## Every number the manuscript quotes from the sweep, labeled by topic.
numbers_sweep <- summary_numbers_sweep(sw_grid, sc_grid, sc_all, dt_cyc, CFG)
print(numbers_sweep, nrows = 100)
