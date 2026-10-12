# =============================================================================
# Descriptive figures of cyclosporiasis case reporting, from the aggregated counts the
# nowcast uses (no baselinenowcast dependency).
#
# Every figure uses only settled reference dates, at least mature_buffer days before the
# as-of date. Recent dates are missing their late reports, which would make delays look
# short and pull down the recent end of the seasonal curve.
#
# Uses the settings and data loaded by cyc_nowcast.R. Run that file first.
#
# Requires: data.table, ggplot2.
# =============================================================================

suppressWarnings(suppressMessages({
  library(data.table)
  library(ggplot2)
}))
if (!exists("CFG"))
  stop("Run cyc_nowcast.R first: this script uses its settings.")

# ---------------------------------------------------------------------------
# CONFIG
# ---------------------------------------------------------------------------
# Settings for these figures only. The as-of date, season, max_delay, and training
# seasons are copied from CFG in cyc_nowcast.R when this block runs. After changing
# them there, run this block again.
CFG_EDA <- list(
  mature_buffer = 30L,     # days. Reference dates at least this old are "settled".
  # Completeness levels (the share of reports received by a given delay), used to
  # justify max_delay. These are not the nowcast's prediction interval levels.
  targets       = c(0.95, 0.99),
  cdf_max       = 45L     # x-limit (days) for the completeness curve
)
CFG_EDA <- c(CFG_EDA, CFG[c("asof", "season_months", "max_delay", "train_years")])

# ---------------------------------------------------------------------------
# FUNCTIONS
# ---------------------------------------------------------------------------

# Weekday index from 0 (Sunday) to 6 (Saturday), the same in any language setting.
# The labels are in .DOW7.
.dow_idx <- function(x) as.integer(format(x, "%w"))

# The figures' as-of date: cfg$asof, or the latest report when that is NULL.
.eda_asof <- function(d, cfg)
  if (is.null(cfg$asof)) max(d$report_date) else as.Date(cfg$asof)

# Caption sentence stating that only diagnoses at least mature_buffer days before the
# as-of date are shown.
.settled_sentence <- function(d, cfg, n)
  sprintf(paste0("Only diagnoses at least %d days before the as-of date (%s) are shown, so ",
                 "reporting is essentially complete; n = %s cases."),
          cfg$mature_buffer, .us_date(.eda_asof(d, cfg)), format(n, big.mark = ","))

# The Saturday that ends the MMWR week (Sunday to Saturday) containing `d`. This avoids
# cut(, "week"), which starts weeks on Monday.
.mmwr_week_ending <- function(d) {
  d <- as.Date(d); d + (6L - as.integer(format(d, "%w")))
}

# Week-ending axis with weekly minor ticks and a label every `every` weeks, counted back
# from the latest week. Each label shows the MMWR week under the date.
.week_x_scale <- function(week_ending, every = 13L) {
  we  <- seq(min(week_ending), max(week_ending), by = 7L)
  maj <- rev(we[seq(length(we), 1L, by = -every)])
  # Half a week of room at each end. Bars are centered on their week-ending date, and
  # limits at the first and last dates would cut those two bars off.
  ggplot2::scale_x_date(breaks = maj, minor_breaks = we, limits = range(we) + c(-4L, 4L),
                        labels = sprintf("%s\nwk %d", format(maj, "%m/%d/%y"),
                                         .mmwr_week(.win_wed(maj))),
                        guide = .minor_ticks_guide(),
                        expand = ggplot2::expansion(mult = c(0.01, 0.01)))
}

# Saturdays ending the MMWR weeks that lie wholly between the first diagnosis and the
# settled cutoff. Partial weeks at the edges would show falsely low counts.
.complete_week_endings <- function(s, d, cfg) {
  cutoff <- .eda_asof(d, cfg) - cfg$mature_buffer
  lo     <- min(s$reference_date)
  first  <- .mmwr_week_ending(lo)
  if (first - 6L < lo) first <- first + 7L
  last   <- .mmwr_week_ending(cutoff)
  if (last > cutoff) last <- last - 7L
  if (last < first) return(as.Date(character()))
  seq(first, last, by = 7L)
}

# Expands the aggregated counts (reference_date, report_date, count) to one row per
# case, so every statistic below can treat a row as a case. Keeps reports through the
# as-of date and adds the delay and the settled flag.
prep_cyc <- function(counts, cfg = CFG_EDA) {
  d <- as.data.table(counts)
  need <- c("reference_date", "report_date", "count")
  if (!all(need %in% names(d)))
    stop("prep_cyc() takes aggregated counts with columns ", paste(need, collapse = ", "),
         " -- the same input as cyc_nowcast.R (dt_cyc).")
  d <- d[rep(seq_len(.N), count), .(reference_date, report_date)]
  d[, reference_date := as.Date(reference_date)]
  d[, report_date    := as.Date(report_date)]
  d <- d[!is.na(reference_date) & !is.na(report_date)]
  d[, delay := as.integer(report_date - reference_date)]
  n_neg <- sum(d$delay < 0)
  if (n_neg) message("Dropping ", n_neg, " record(s) with negative delay.")
  d <- d[delay >= 0]
  if (!is.null(cfg$asof)) {
    a <- as.Date(cfg$asof)
    if (is.na(a) || a > max(d$report_date) || a < min(d$report_date))
      stop("CFG$asof = ", format(cfg$asof), " is outside the data's report dates (",
           min(d$report_date), " to ", max(d$report_date), "). Use NULL for all data.")
    d <- d[report_date <= a]
  }
  d[, settled := reference_date <= (.eda_asof(d, cfg) - cfg$mature_buffer)]
  d[]
}

# ---- Seasonality and sparsity ---------------------------------------------
fig_seasonality <- function(d, cfg = CFG_EDA) {
  s <- d[settled == TRUE]
  s[, week_ending := .mmwr_week_ending(reference_date)]
  we_grid <- .complete_week_endings(s, d, cfg)
  wk <- s[, .(cases = .N), by = week_ending][order(week_ending)]
  wk <- wk[week_ending %in% we_grid]
  dxr <- sprintf("%s to %s", .us_date(min(we_grid) - 6L),
                 .us_date(max(we_grid)))
  # In-season weeks are colored, to check the season window against the data.
  sm <- cfg$season_months
  wk[, mon := data.table::month(week_ending - 3L)]     # month of the week's Wednesday
  lab_in  <- if (is.null(sm)) NA_character_ else sprintf("In-season (%s-%s)", month.abb[sm[1]], month.abb[sm[2]])
  lab_off <- "Off-season"
  wk[, season := if (is.null(sm)) lab_off
                 else ifelse(mon >= sm[1] & mon <= sm[2], lab_in, lab_off)]
  cols <- if (is.null(sm)) setNames("#2166ac", lab_off)
          else setNames(c("#2166ac", "grey72"), c(lab_in, lab_off))
  p <- ggplot(wk, aes(week_ending, cases, fill = season)) +
    geom_col(width = 6) +
    scale_fill_manual(values = cols, breaks = names(cols), name = NULL) +
    .week_x_scale(we_grid, every = 26L) +
    scale_y_continuous(n.breaks = 8, expand = expansion(mult = c(0, 0.2)),  # headroom for the legend
                       guide = .minor_ticks_guide()) +
    labs(x = "Week-ending of diagnosis", y = "Cases") +
    .theme_cyc(base_size = 16) +
    theme(axis.text.x = element_text(size = 12, lineheight = 0.95),
          panel.grid = element_blank(),
          # Legend inside the panel at the top left, over the off-season start of the
          # record.
          legend.justification = c(0, 1), legend.direction = "horizontal",
          legend.background = element_rect(fill = grDevices::adjustcolor("white", 0.8), colour = NA),
          plot.margin = margin(5.5, 18, 5.5, 5.5)) +   # room for the last date label
    (if (is.null(sm)) theme(legend.position = "none")
     else if (utils::packageVersion("ggplot2") >= "3.5.0")
       theme(legend.position = "inside", legend.position.inside = c(0.01, 0.99))
     else theme(legend.position = c(0.01, 0.99)))
  title   <- "Weekly cyclosporiasis cases among New York City residents, by diagnosis week"
  caption <- paste0(dxr, ". ", .settled_sentence(d, cfg, sum(wk$cases)))
  list(plot = p, title = title, caption = caption, data = wk)
}

# ---- Day-of-week, diagnosis vs. reporting ---------------------------------
fig_dow <- function(d, cfg = CFG_EDA) {
  s    <- d[settled == TRUE]
  P_DX <- "By diagnosis date"
  P_RP <- "By report date"
  dx <- s[, .(cases = .N), by = .(dow = .DOW7[.dow_idx(reference_date) + 1L])][, process := P_DX]
  rp <- s[, .(cases = .N), by = .(dow = .DOW7[.dow_idx(report_date) + 1L])][, process := P_RP]
  dd <- rbind(dx, rp)
  # Fills in the 7 x 2 grid so a weekday with no cases shows 0 instead of a gap.
  full <- as.data.table(expand.grid(dow = .DOW7, process = c(P_DX, P_RP),
                                    stringsAsFactors = FALSE))
  dd <- merge(full, dd, by = c("dow", "process"), all.x = TRUE)
  dd[is.na(cases), cases := 0L]
  dd[, dow := factor(dow, levels = .DOW7)]
  dd[, process := factor(process, levels = c(P_DX, P_RP))]
  p <- ggplot(dd, aes(dow, cases, fill = process)) +
    geom_col(show.legend = FALSE) +
    facet_wrap(~ process) +
    scale_fill_manual(values = c("#2166ac", "#b2182b")) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.05)), guide = .minor_ticks_guide()) +
    labs(x = NULL, y = "Cases") +
    .theme_cyc(base_size = 16) +
    theme(panel.grid = element_blank())
  title   <- "Day of week of diagnosis and of reporting"
  caption <- paste("The same cases counted by diagnosis date (left) and by report date (right).",
                   .settled_sentence(d, cfg, nrow(s)))
  list(plot = p, title = title, caption = caption,
       data = dcast(dd, dow ~ process, value.var = "cases"))
}

# ---- Cumulative reporting completeness by delay ---------------------------
# Justifies max_delay.
fig_completeness <- function(d, cfg = CFG_EDA, season_only = TRUE, years = cfg$train_years) {
  .asof0 <- .eda_asof(d, cfg)       # as-of date, taken before subsetting
  # Keeps in-season diagnosis months in the training seasons, leaving out the holdout
  # season as the sweep does. Filters `d` and not just the settled rows, so the caption
  # describes the same subset.
  if (isTRUE(season_only) && !is.null(cfg$season_months))
    d <- d[data.table::month(reference_date) >= cfg$season_months[1] &
           data.table::month(reference_date) <= cfg$season_months[2]]
  if (!is.null(years)) d <- d[data.table::year(reference_date) %in% years]
  s  <- d[settled == TRUE]
  mx <- min(cfg$cdf_max, max(s$delay))
  cdf <- data.table(delay = 0:mx)
  cdf[, prop := vapply(delay, function(k) mean(s$delay <= k), numeric(1))]
  targets <- sort(cfg$targets)
  d_hits  <- vapply(targets, function(t) {
    h <- cdf[prop >= t, if (.N) min(delay) else NA_integer_]; as.integer(h) }, integer(1))
  lab <- function(i) if (is.na(d_hits[i])) "?" else as.character(d_hits[i])
  p <- ggplot(cdf, aes(delay, prop)) +
    geom_hline(yintercept = targets, linetype = "dashed", colour = "grey55") +
    geom_vline(xintercept = cfg$max_delay, linetype = "dotted", colour = "#b2182b") +
    geom_line(colour = "#2166ac", linewidth = 0.9) +
    geom_point(colour = "#2166ac", size = 1.8) +
    annotate("text", x = cfg$max_delay, y = 0.05, hjust = -0.08, size = 4.5,
             colour = "#b2182b", label = sprintf("max_delay = %d d", cfg$max_delay)) +
    # Target labels go at the left, where the curve is low. The highest sits above its
    # line and the rest below theirs, so close targets (95% and 99%) do not overlap.
    annotate("text", x = 0, y = targets, hjust = 0, size = 4.5, colour = "grey30",
             vjust = ifelse(seq_along(targets) == length(targets), -0.4, 1.4),
             label = sprintf("%.0f%%", 100 * targets)) +
    scale_y_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, 1),
                       breaks = seq(0, 1, by = 0.2), expand = expansion(mult = c(0, 0.07)),
                       guide = .minor_ticks_guide()) +
    labs(x = "Delay from diagnosis to report (days)",
         y = "Cumulative % of reports received") +
    .theme_cyc(base_size = 16) +
    theme(panel.grid = element_blank())
  # e.g. "95% of cases were reported within 7 days, and 99% within 34."
  days <- vapply(seq_along(targets), lab, character(1)); pcts <- sprintf("%.0f%%", 100 * targets)
  hits <- c(sprintf("%s of cases were reported within %s days", pcts[1], days[1]),
            sprintf("%s within %s", pcts[-1], days[-1]))
  hits <- if (length(hits) > 1) paste0(paste(hits[-length(hits)], collapse = ", "), ", and ",
                                       hits[length(hits)]) else hits
  title   <- "Cumulative reporting completeness of cyclosporiasis cases among New York City residents"
  caption <- paste0(if (isTRUE(season_only)) "In-season diagnoses" else "Diagnoses",
                    if (!is.null(years)) paste0(" in ", paste(range(years), collapse = "–")) else "",
                    " (n = ", format(nrow(s), big.mark = ","), "). ", hits, ".")
  # Added only when the settled-data rule removed diagnoses from the period shown.
  if (any(!d$settled))
    caption <- paste0(caption, sprintf(" Diagnoses within %d days of the as-of date (%s) are excluded, since their reporting is incomplete.",
                                       cfg$mature_buffer, .us_date(.asof0)))
  list(plot = p, title = title, caption = caption, data = cdf,
       thresholds = data.table(target = targets, d_hit = d_hits))
}

# ===========================================================================
# RUN  -- first run cyc_nowcast.R (at least through Step 1, which loads the data),
# then everything above once, then these steps one at a time.
# ===========================================================================

if (!exists("dt_cyc"))
  stop("No case data loaded: run cyc_nowcast.R first (at least through Step 1).")

## ---- Step 1: prepare the data ---------------------------------------------
cfg <- CFG_EDA
d   <- prep_cyc(dt_cyc, cfg)

d[, .(cases = .N,
      first_ref = min(reference_date), last_ref = max(reference_date),
      settled_cases = sum(settled))]

## ---- Step 2: delay quantiles (supports max_delay) -------------------------
d[settled == TRUE, as.list(round(quantile(delay, c(.5, .9, .95, .99))))]

## ---- Step 3: seasonality ---------------------------------------------------
f1 <- fig_seasonality(d, cfg); f1$plot; print_caption(f1)
# ggplot2::ggsave("cyc_seasonality.png", f1$plot, width = 9, height = 5, dpi = 120)

## ---- Step 4: day-of-week, diagnosis vs reporting ---------------------------
f2 <- fig_dow(d, cfg); f2$plot; print_caption(f2)
f2$data
# ggplot2::ggsave("cyc_day_of_week.png", f2$plot, width = 9, height = 5, dpi = 120)

## ---- Step 5: reporting completeness by delay -------------------------------
f3 <- fig_completeness(d, cfg); f3$plot; print_caption(f3)
f3$thresholds                 # delays at which each target is reached
# ggplot2::ggsave("cyc_completeness_by_delay.png", f3$plot, width = 9, height = 5, dpi = 120)

