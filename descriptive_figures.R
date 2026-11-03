# =============================================================================
# To help choose season_months and max_delay, this script makes seasonality,
# day-of-week, and reporting-delay figures from the same counts the nowcast uses.
#
# Uses the settings and data loaded by nowcast.R. Run that file first.
# =============================================================================

if (!exists("CFG"))
  stop("Run nowcast.R first. This script uses its settings.")

# ---------------------------------------------------------------------------
# CONFIG
# ---------------------------------------------------------------------------
# Settings for these figures only. The rest are copied from CFG in nowcast.R when this
# block runs. After changing CFG, run this block again.
CFG_EDA <- list(
  # Completeness levels (the proportion of reports received by a given delay) marked on
  # the reporting-completeness curve to help choose max_delay.
  targets       = c(0.95, 0.99),
  cdf_max       = 45L     # days on the reporting-completeness curve's x-axis. The
                          # post-season curve also drops cases under this many days old
                          # and reports that came later than this.
)
CFG_EDA <- c(CFG_EDA, CFG[c("asof", "record_start", "record_end", "reports_through", "disease",
                            "jurisdiction", "reference_label", "season_months", "max_delay", "past_years",
                            "eventual_days_final")])

# ---------------------------------------------------------------------------
# FUNCTIONS
# ---------------------------------------------------------------------------

# Weekday index from 0 (Sunday) to 6 (Saturday), the same in any language setting.
# The labels are in .DOW7.
.dow_idx <- function(x) as.integer(format(x, "%w"))

# The figures' as-of date is cfg$asof, or the last report date the data cover when that
# is NULL.
.eda_asof <- function(d, cfg)
  if (is.null(cfg$asof)) .reports_end(cfg, max(d$report_date)) else as.Date(cfg$asof)

# Caption sentences giving the reference dates shown and the last day of reports used.
.settled_sentence <- function(d, cfg, n)
  sprintf(paste0("Only cases with %s at least %d days before the as-of date (%s), the last ",
                 "day of reports used, are shown (n = %s cases). The counts include only cases ",
                 "reported by that date, and the most recent weeks may still lack late reports."),
          .a_ref(cfg), cfg$eventual_days_final, .us_date(.eda_asof(d, cfg)), format(n, big.mark = ","))

# The Saturday that ends the MMWR week (Sunday to Saturday) containing `d`.
.mmwr_week_ending <- function(d) {
  d <- as.Date(d); d + (6L - as.integer(format(d, "%w")))
}

# Week-ending axis with weekly minor ticks and a label every `every` weeks, counted back
# from the latest week. Each label shows the MMWR week under the date.
.week_x_scale <- function(week_ending, every = 13L) {
  we  <- seq(min(week_ending), max(week_ending), by = 7L)
  maj <- rev(we[seq(length(we), 1L, by = -every)])
  # Half a week of room at each end keeps the first and last bars, which are centered on
  # their week-ending dates, inside the panel.
  ggplot2::scale_x_date(breaks = maj, minor_breaks = we, limits = range(we) + c(-4L, 4L),
                        labels = sprintf("%s\nwk %d", format(maj, "%m/%d/%y"),
                                         .mmwr_week(.win_wed(maj))),
                        guide = .minor_ticks_guide(),
                        expand = ggplot2::expansion(mult = c(0.01, 0.01)))
}

# Saturdays ending the MMWR weeks that lie wholly between cfg$record_start and the
# settled cutoff. Partial weeks at the edges would show falsely low counts.
.complete_week_endings <- function(d, cfg) {
  cutoff <- .eda_asof(d, cfg) - cfg$eventual_days_final
  lo     <- .record_start(cfg, min(d$reference_date))
  if (min(d$reference_date) < lo)
    stop("The data have reference dates from ", .us_date(min(d$reference_date)),
         ", before CFG$record_start (", .us_date(lo), ").")
  first  <- .mmwr_week_ending(lo)
  if (first - 6L < lo) first <- first + 7L
  last   <- .mmwr_week_ending(cutoff)
  if (last > cutoff) last <- last - 7L
  if (last < first) return(as.Date(character()))
  seq(first, last, by = 7L)
}

# The dates the complete weeks span, for captions.
.weeks_span <- function(we) sprintf("%s to %s", .us_date(min(we) - 6L), .us_date(max(we)))


# Expands the aggregated counts (reference_date, report_date, count) to one row per
# case for the statistics below. Keeps reports through the as-of date and adds the
# delay and the settled flag.
prep_cyc <- function(counts, cfg = CFG_EDA) {
  d <- as.data.table(counts)
  need <- c("reference_date", "report_date", "count")
  if (!all(need %in% names(d)))
    stop("prep_cyc() takes aggregated counts with columns ", paste(need, collapse = ", "),
         ", the same input as nowcast.R.")
  d <- d[rep(seq_len(.N), count), .(reference_date, report_date)]
  d[, reference_date := as.Date(reference_date)]
  d[, report_date    := as.Date(report_date)]
  d <- d[!is.na(reference_date) & !is.na(report_date)]
  d[, delay := as.integer(report_date - reference_date)]
  if (!is.null(cfg$asof)) {
    a <- as.Date(cfg$asof)
    if (is.na(a) || a > max(d$report_date) || a < min(d$report_date))
      stop("CFG$asof (", .us_date(cfg$asof), ") is outside the data's report dates (",
           .us_date(min(d$report_date)), " to ", .us_date(max(d$report_date)), "). Use NULL for all data.")
    d <- d[report_date <= a]
  }
  d[, settled := reference_date <= (.eda_asof(d, cfg) - cfg$eventual_days_final)]
  d[]
}

# ---- Seasonality and sparsity ---------------------------------------------
fig_seasonality <- function(d, cfg = CFG_EDA) {
  s <- d[settled == TRUE]
  s[, week_ending := .mmwr_week_ending(reference_date)]
  we_grid <- .complete_week_endings(d, cfg)
  wk <- s[, .(cases = .N), by = week_ending][order(week_ending)]
  wk <- wk[week_ending %in% we_grid]
  dxr <- .weeks_span(we_grid)
  # In-season weeks are colored, to check the season window against the data.
  sm <- cfg$season_months
  wk[, mon := data.table::month(week_ending - 3L)]     # month of the week's Wednesday
  lab_in  <- if (is.null(sm)) NA_character_ else sprintf("In-season (%s-%s)", month.abb[sm[1]], month.abb[sm[2]])
  lab_off <- "Off-season"
  wk[, season := if (is.null(sm)) lab_off
                 else ifelse(.in_months(mon, as.integer(sm)), lab_in, lab_off)]
  cols <- if (is.null(sm)) setNames(.BLUE, lab_off)
          else setNames(c(.BLUE, "grey72"), c(lab_in, lab_off))
  p <- ggplot(wk, aes(week_ending, cases, fill = season)) +
    geom_col(width = 6) +
    scale_fill_manual(values = cols, breaks = names(cols), name = NULL) +
    .week_x_scale(we_grid, every = 26L) +
    scale_y_continuous(n.breaks = 8, expand = expansion(mult = c(0, 0.2)),  # headroom for the legend
                       guide = .minor_ticks_guide()) +
    labs(x = paste0(.ref_cap(cfg), ", week ending"), y = "Cases") +
    .theme_cyc() +
    theme(axis.text.x = element_text(lineheight = 0.95),
          panel.grid = element_blank(),
          # Legend inside the panel at the top left, over the off-season start of the
          # record.
          legend.justification = c(0, 1), legend.direction = "horizontal",
          legend.background = element_rect(fill = grDevices::adjustcolor("white", 0.8), colour = NA),
          plot.margin = margin(5.5, 30, 5.5, 5.5)) +   # room for the last date label
    (if (is.null(sm)) theme(legend.position = "none")
     else theme(legend.position = "inside", legend.position.inside = c(0.01, 0.99)))
  title   <- paste0("Weekly ", cfg$disease, " cases among ", cfg$jurisdiction, " residents by ",
                    cfg$reference_label, ", ", dxr)
  caption <- paste0("Axis labels give the week-ending date and the week of the year.",
                    if (!is.null(sm)) sprintf(" In-season weeks (%s to %s) are shown darker.",
                                              month.name[sm[1]], month.name[sm[2]]),
                    " ", .settled_sentence(d, cfg, sum(wk$cases)))
  list(plot = p, title = title, caption = caption, data = wk)
}

# ---- Day-of-week, reference date vs. report date --------------------------
fig_dow <- function(d, cfg = CFG_EDA) {
  # The complete weeks of fig_seasonality(), in which each weekday occurs equally often.
  we   <- .complete_week_endings(d, cfg)
  s    <- d[settled == TRUE & .mmwr_week_ending(reference_date) %in% we]
  P_DX <- paste("By", cfg$reference_label)
  P_RP <- "By report date"
  dx <- s[, .(cases = .N), by = .(dow = .DOW7[.dow_idx(reference_date) + 1L])][, process := P_DX]
  rp <- s[, .(cases = .N), by = .(dow = .DOW7[.dow_idx(report_date) + 1L])][, process := P_RP]
  dd <- rbind(dx, rp)
  # Fills in the 7 x 2 grid with 0 for a weekday with no cases.
  full <- as.data.table(expand.grid(dow = .DOW7, process = c(P_DX, P_RP),
                                    stringsAsFactors = FALSE))
  dd <- merge(full, dd, by = c("dow", "process"), all.x = TRUE)
  dd[is.na(cases), cases := 0L]
  dd[, dow := factor(dow, levels = .DOW7)]
  dd[, process := factor(process, levels = c(P_DX, P_RP))]
  p <- ggplot(dd, aes(dow, cases)) +
    geom_col(fill = .BLUE) +
    facet_wrap(~ process) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.05)), guide = .minor_ticks_guide()) +
    labs(x = NULL, y = "Cases") +
    .theme_cyc() +
    theme(panel.grid = element_blank())
  title   <- paste0(.ref_cap(cfg), " and report date of ", cfg$disease, " cases among ",
                    cfg$jurisdiction, " residents by day of the week, ", .weeks_span(we))
  caption <- paste(sprintf("The same cases counted by %s (left) and by report date (right).",
                           cfg$reference_label),
                   .settled_sentence(d, cfg, nrow(s)))
  list(plot = p, title = title, caption = caption,
       data = dcast(dd, dow ~ process, value.var = "cases"))
}

# ---- Cumulative reporting completeness by delay ---------------------------
# Supports the choice of max_delay.
fig_completeness <- function(d, cfg = CFG_EDA, season_only = TRUE, years = cfg$past_years) {
  .asof0 <- .eda_asof(d, cfg)       # as-of date, taken before subsetting
  # Keeps in-season reference months in the seasons `years`, as the sweep does.
  # Filtering `d` itself keeps the caption's counts on the same subset.
  if (isTRUE(season_only) && !is.null(cfg$season_months))
    d <- d[.in_months(data.table::month(reference_date), as.integer(cfg$season_months))]
  if (!is.null(years)) d <- d[.season_of_date(reference_date, cfg) %in% years]
  # Reference dates at least cdf_max days old, for which every delay the curve shows
  # could already have been reported.
  old <- d$reference_date <= .asof0 - cfg$cdf_max
  s  <- d[old]
  mx <- min(cfg$cdf_max, max(s$delay))
  cdf <- data.table(delay = 0:mx)
  cdf[, prop := vapply(delay, function(k) mean(s$delay <= k), numeric(1))]
  targets <- sort(cfg$targets)
  d_hits  <- vapply(targets, function(t) {
    h <- cdf[prop >= t, if (.N) min(delay) else NA_integer_]; as.integer(h) }, integer(1))
  lab <- function(i) if (is.na(d_hits[i])) "?" else as.character(d_hits[i])
  # max_delay is chosen as the delay at the highest target (99%), from in-season
  # cases in the past seasons. Prints a message if CFG$max_delay differs.
  k <- length(targets); top <- d_hits[k]
  if (isTRUE(season_only) && setequal(years, cfg$past_years) && !identical(top, as.integer(cfg$max_delay)))
    message(sprintf(paste0("In these data %.0f%% of cases were reported within %s days, but CFG$max_delay ",
                           "is %d. See \"Using your own data\" in the README."),
                    100 * targets[k], if (is.na(top)) paste("more than", cfg$cdf_max) else top,
                    as.integer(cfg$max_delay)))
  p <- ggplot(cdf, aes(delay, prop)) +
    geom_hline(yintercept = targets, linetype = "dashed", colour = "grey55") +
    geom_vline(xintercept = cfg$max_delay, linetype = "dotted", colour = "black") +
    geom_line(colour = .BLUE, linewidth = 0.9) +
    geom_point(colour = .BLUE, size = 1.3) +
    # The label sits low in the panel, right of the line when there's room, otherwise left
    # of it. The curve starts low at the left.
    annotate("text", x = cfg$max_delay, y = 0.03, size = .label_size(), colour = "black",
             hjust = if (mx - cfg$max_delay >= 0.4 * mx) -0.05 else 1.05, vjust = 0,
             lineheight = 0.9, label = sprintf("Maximum delay\n(%d days)", cfg$max_delay)) +
    # Target labels go at the left, where the curve is low. The highest sits above its
    # line and the rest below theirs, which keeps close targets (95% and 99%) apart.
    annotate("text", x = 0, y = targets, hjust = 0, size = .label_size(), colour = "black",
             vjust = ifelse(seq_along(targets) == length(targets), -0.4, 1.4),
             label = sprintf("%.0f%%", 100 * targets)) +
    scale_y_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, 1),
                       breaks = seq(0, 1, by = 0.2), expand = expansion(mult = c(0, 0.07)),
                       guide = .minor_ticks_guide()) +
    labs(x = paste("Days from", cfg$reference_label, "to report date"),
         y = "Cumulative % reported") +
    .theme_cyc() +
    theme(panel.grid = element_blank())
  # e.g. "Of these, 95% were reported within 7 days and 99% within 34."
  days <- vapply(seq_along(targets), lab, character(1)); pcts <- sprintf("%.0f%%", 100 * targets)
  hits <- paste0("Of these, ", .and_list(c(sprintf("%s were reported within %s days", pcts[1], days[1]),
                                           sprintf("%s within %s", pcts[-1], days[-1]))))
  lines <- sprintf("Dashed lines mark %s, and the dotted line marks the maximum delay.", .and_list(pcts))
  # When the highest target falls on another day, the caption gives the share reported
  # within max_delay, which is the gap the figure shows.
  md  <- as.integer(cfg$max_delay)
  gap <- if (!identical(top, md) && md <= mx)
           sprintf(" The maximum delay (%d days) captured %.1f%% of them.", md, 100 * cdf[delay == md, prop])
         else ""
  # The title names the seasons, as "2023–2025 seasons" or "2026 season", which
  # distinguishes the past and current seasons' figures.
  ys <- sort(as.integer(years)); yl <- .season_label(ys, cfg)
  yr_lab <- if (length(ys) > 2L && all(diff(ys) == 1L))
              paste0(yl[1], if (identical(yl, as.character(ys))) "–" else " to ", yl[length(yl)])
            else .and_list(yl)
  title   <- paste0("Cumulative reporting completeness of ", cfg$disease, " cases among ", cfg$jurisdiction,
                    " residents", if (length(ys)) paste0(", ", yr_lab, if (length(ys) > 1L) " seasons" else " season"))
  sm <- cfg$season_months
  in_season <- isTRUE(season_only) && !is.null(sm)
  # Last day of the season's last month (in a non-leap year).
  sm_end <- as.integer(format(as.Date(sprintf("2001-%02d-01", sm[2] %% 12L + 1L)) - 1L, "%d"))
  # Reference dates after `cut` have fewer than cdf_max days of reports and are left out.
  # For one season, the date range ends at the cutoff.
  cut <- .asof0 - cfg$cdf_max
  one <- in_season && length(years) == 1L && any(!old)
  sd1 <- if (one) .season_dates(years, cfg)
  caption <- paste0(if (in_season || !is.null(years)) paste("Cases with", .a_ref(cfg)) else "All cases",
                    if (one) paste0(" from ", .us_range(sd1[1], min(sd1[2], cut)))
                    else if (in_season) sprintf(" from %s 1 to %s %d", month.name[sm[1]], month.name[sm[2]], sm_end),
                    if (!is.null(years) && !one) {
                      yl <- .season_label(sort(years), cfg)
                      paste0(if (in_season) " of " else " in ",
                             if (identical(yl, as.character(sort(years)))) .and_list(yl)
                             else paste0("the ", .and_list(yl), " seasons")) },
                    " (n = ", format(nrow(s), big.mark = ","), ")",
                    if (one) sprintf(", the season's cases with at least %d days of reports, which were received through %s",
                                     cfg$cdf_max, .us_date(.asof0)),
                    if (!is.null(years) && setequal(years, cfg$past_years))
                      ", the seasons used to set the maximum reporting delay",
                    ". ", hits, ".", gap, " ", lines)
  # Several seasons with a cutoff name the dates left out.
  if (any(!old) && !one)
    caption <- paste0(caption, sprintf(paste(" Cases with %s after %s are excluded, since they had fewer than %d",
                                             "days of reports, which were received through %s."),
                                       .a_ref(cfg), .us_date(cut), cfg$cdf_max, .us_date(.asof0)))
  list(plot = p, title = title, caption = caption, data = cdf,
       thresholds = data.table(target = targets, delay_days = d_hits))
}

# ===========================================================================
# RUN  -- run everything above this line once, then run the steps below one at a time.
# Run before the season to choose season_months and max_delay, and after it (the end of
# Step 4) to check the season's reporting delay. Lines starting with ## explain a step.
# To run an optional line, such as saving a figure, remove the # from its start.
# ===========================================================================
if (!exists("dt_cyc"))
  stop("No case data loaded. Run nowcast.R first, at least through Step 1.")

## ---- Step 1: prepare the data ---------------------------------------------
cfg <- CFG_EDA
d   <- prep_cyc(dt_cyc, cfg)
## Cases, the range of reference dates, and the settled cases, those whose reference
## date has at least eventual_days_final days of reports.
d[, .(cases = .N,
      first_ref = min(reference_date), last_ref = max(reference_date),
      settled_cases = sum(settled))]

## ---- Step 2: seasonality (supports season_months) ---------------------------
f1 <- fig_seasonality(d, cfg); f1$plot; print_caption(f1)
# save_cyc_fig("seasonality.png", f1$plot, width = 6.5, height = 3.4)

## ---- Step 3: day-of-week, reference date vs. report date -------------------
f2 <- fig_dow(d, cfg); f2$plot; print_caption(f2)
f2$data                       # the counts plotted
# save_cyc_fig("day_of_week.png", f2$plot, width = 6.5, height = 2.8, max_px = Inf)

## ---- Step 4: reporting completeness by delay (supports max_delay) ----------
## Prints a message if the 99% delay differs from CFG$max_delay.
f3 <- fig_completeness(d, cfg); f3$plot; print_caption(f3)
f3$thresholds                 # delays at which each target is reached
# save_cyc_fig("completeness_by_delay.png", f3$plot, width = 5, height = 3.2)
## After the season ends, the same curve for that season, with every report the
## data cover. The curve shows how many cases arrive after max_delay, to set
## eventual_days_final. The curve includes the cases reported within cdf_max days of their
## reference date, for reference dates at least cdf_max days before the last report.
# cfg_ps <- modifyList(CFG_EDA, list(asof = NULL))
# d_ps   <- prep_cyc(dt_cyc, cfg_ps)[delay <= cfg_ps$cdf_max]
# f3_ps  <- fig_completeness(d_ps, cfg_ps, years = CFG$current_year)
# f3_ps$plot; print_caption(f3_ps)
# f3_ps$thresholds
# save_cyc_fig(paste0("completeness_by_delay_", CFG$current_year, ".png"), f3_ps$plot, width = 5, height = 3.2)

