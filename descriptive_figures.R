# =============================================================================
# To help choose season_months and max_delay, this script makes seasonality,
# day-of-week, and reporting-delay figures from the same counts the nowcast uses. After
# the season, it also shows how reporting delays shifted during that season, which might
# explain changes in nowcast accuracy.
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
.eda_shared <- c("asof", "record_start", "record_end", "reports_through", "disease",
                 "population", "reference_label", "season_months", "max_delay", "past_years",
                 "current_year", "eventual_days_final", "review_weekday")
# A CFG from an older nowcast.R lacks newer settings, which would leave figure text blank.
# asof, record_end, and reports_through may be left out of CFG on purpose (NULL).
if (length(.missing <- setdiff(.eda_shared, c(names(CFG), "asof", "record_end", "reports_through"))))
  stop("CFG has no ", paste(.missing, collapse = ", "), ". Rerun nowcast.R from the top through ",
       "Step 1, which builds CFG, then rerun this script.")
CFG_EDA <- c(CFG_EDA, CFG[.eda_shared])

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

# Caption sentence giving the reference dates shown and the last day of reports used.
.settled_sentence <- function(d, cfg, n)
  sprintf(paste0("Only cases with %s at least %d days before the as-of date (%s), the last ",
                 "day of reports used, are shown (n = %s cases)."),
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
  title   <- paste0("Weekly ", cfg$disease, " cases among ", cfg$population, " by ",
                    cfg$reference_label, ", ", dxr)
  caption <- .settled_sentence(d, cfg, sum(wk$cases))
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
  title   <- paste0(.ref_cap(cfg), " and report date of cases by day of the week, ", .weeks_span(we))
  caption <- .settled_sentence(d, cfg, nrow(s))
  list(plot = p, title = title, caption = caption,
       data = dcast(dd, dow ~ process, value.var = "cases"))
}

# ---- Cumulative reporting completeness by delay ---------------------------
# Supports the choice of max_delay. `compare_years` adds a second curve for those seasons.
fig_completeness <- function(d, cfg = CFG_EDA, season_only = TRUE, years = cfg$past_years,
                             compare_years = NULL) {
  .asof0 <- .eda_asof(d, cfg)       # as-of date, taken before subsetting
  comparing <- !is.null(compare_years)
  # Keeps in-season reference months in the seasons `years`, as the sweep does.
  # Filtering `d` itself keeps the caption's counts on the same subset.
  if (isTRUE(season_only) && !is.null(cfg$season_months))
    d <- d[.in_months(data.table::month(reference_date), as.integer(cfg$season_months))]
  # Compared curves count the same reports. A curve with later reports in its total would
  # otherwise sit lower at every delay.
  if (comparing) d <- d[delay <= cfg$cdf_max]
  d_all <- d
  if (!is.null(years)) d <- d[.season_of_date(reference_date, cfg) %in% years]
  # Reference dates at least cdf_max days old, for which every delay the curve shows
  # could already have been reported.
  old <- d$reference_date <= .asof0 - cfg$cdf_max
  s  <- d[old]
  s2 <- if (comparing) d_all[.season_of_date(reference_date, cfg) %in% compare_years &
                               reference_date <= .asof0 - cfg$cdf_max]
  if (comparing && !nrow(s2))
    stop("fig_completeness() found no cases to compare in compare_years. Check that the data cover those seasons.")
  mx <- min(cfg$cdf_max, max(s$delay, s2$delay))
  targets <- sort(cfg$targets)
  .curve <- function(x) {
    out <- data.table(delay = 0:mx)
    out[, prop := vapply(delay, function(k) mean(x$delay <= k), numeric(1))]
    out
  }
  .hits <- function(curve) vapply(targets, function(t) {
    h <- curve[prop >= t, if (.N) min(delay) else NA_integer_]; as.integer(h) }, integer(1))
  cdf    <- .curve(s)
  d_hits <- .hits(cdf)
  cdf2   <- if (comparing) .curve(s2)
  hits2  <- if (comparing) .hits(cdf2)
  # max_delay is chosen as the delay at the highest target (99%), from in-season
  # cases in the past seasons. Prints a message if CFG$max_delay differs.
  k <- length(targets); top <- d_hits[k]
  if (isTRUE(season_only) && setequal(years, cfg$past_years) && !identical(top, as.integer(cfg$max_delay)))
    message(sprintf(paste0("In these data %.0f%% of cases were reported within %s days, but CFG$max_delay ",
                           "is %d. See \"Using your own data\" in the README."),
                    100 * targets[k], if (is.na(top)) paste("more than", cfg$cdf_max) else top,
                    as.integer(cfg$max_delay)))
  p <- if (!comparing) {
    ggplot(cdf, aes(delay, prop)) +
      geom_hline(yintercept = targets, linetype = "dashed", colour = "grey55") +
      geom_vline(xintercept = cfg$max_delay, linetype = "dotted", colour = "black") +
      geom_line(colour = .BLUE, linewidth = 0.9) +
      geom_point(colour = .BLUE, size = 1.3) +
      # The label sits low in the panel, right of the line when there's room, otherwise left
      # of it. The curve starts low at the left.
      annotate("text", x = cfg$max_delay, y = 0.03, size = .label_size(), colour = "black",
               hjust = if (mx - cfg$max_delay >= 0.4 * mx) -0.05 else 1.05, vjust = 0,
               lineheight = 0.9, label = sprintf("Maximum delay\n(%d days)", cfg$max_delay))
  } else {
    lab1 <- .seasons_label(years, cfg); lab2 <- .seasons_label(compare_years, cfg)
    both <- rbind(cdf[, .(delay, prop, series = lab1)], cdf2[, .(delay, prop, series = lab2)])
    both[, series := factor(series, levels = c(lab1, lab2))]
    top_row <- seq_along(targets) == length(targets)
    pts <- data.table(delay = c(d_hits, hits2), prop = rep(targets, 2L),
                      series = factor(rep(c(lab1, lab2), each = length(targets)), levels = c(lab1, lab2)),
                      above = rep(top_row, 2L))[!is.na(delay)]
    # The curves differ by marker as well as color (filled circles and open triangles), which
    # tells them apart in black and white, as JMIR requires.
    shp <- setNames(c(16, 2), c(lab1, lab2))
    ggplot(both, aes(delay, prop, colour = series, shape = series)) +
      geom_hline(yintercept = targets, linetype = "dashed", colour = "grey55") +
      geom_line(aes(linewidth = series)) +
      geom_point(size = 1.5, stroke = 0.6) +
      # Each curve's day count at each target. The count sits above the highest line, and
      # below and right of the others, clear of the curve rising from the lower left.
      geom_point(data = pts, size = 3, stroke = 1, show.legend = FALSE) +
      geom_text(data = pts, aes(label = delay, vjust = ifelse(above, -0.7, 1.5), hjust = ifelse(above, 0.5, -0.2)),
                size = .label_size(), fontface = "bold", show.legend = FALSE) +
      scale_colour_manual(values = setNames(c(.BLUE, "black"), c(lab1, lab2)), name = NULL) +
      scale_shape_manual(values = shp, name = NULL) +
      scale_linewidth_manual(values = setNames(c(0.9, 0.6), c(lab1, lab2)), name = NULL)
  }
  p <- p +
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
  if (comparing)
    p <- p + theme(legend.position = "inside", legend.position.inside = c(0.98, 0.05),
                   legend.justification = c(1, 0), legend.background = element_blank(),
                   legend.key = element_blank(), legend.key.width = unit(1.1, "cm"))
  # e.g. "95% were reported within 7 days and 99% within 34 days"
  pcts <- sprintf("%.0f%%", 100 * targets)
  .hits_txt <- function(h) {
    days <- ifelse(is.na(h), "?", as.character(h))
    .and_list(c(sprintf("%s were reported within %s days", pcts[1], days[1]),
                sprintf("%s within %s days", pcts[-1], days[-1])))
  }
  hits <- paste0("Of these, ", .hits_txt(d_hits))
  lines <- if (comparing)
             sprintf("Dashed lines mark %s, and each number gives the days a curve took to reach that percentage.", .and_list(pcts))
           else sprintf("Dashed lines mark %s, and the dotted line marks the maximum delay.", .and_list(pcts))
  # When the highest target falls on another day, the caption gives the percentage reported
  # within max_delay, which is the gap the figure shows.
  md  <- as.integer(cfg$max_delay)
  gap <- if (!comparing && !identical(top, md) && md <= mx)
           sprintf(" The maximum delay (%d days) captured %.1f%% of them.", md, 100 * cdf[delay == md, prop])
         else ""
  # The title names the seasons, which distinguishes the past and current seasons' figures.
  title   <- paste0("Cumulative reporting completeness", if (length(years)) paste0(", ", .seasons_label(years, cfg)),
                    if (comparing) paste0(" compared with the ", .seasons_label(compare_years, cfg)))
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
  if (comparing) {
    used <- if (setequal(compare_years, cfg$past_years)) ", which were used to set the maximum reporting delay" else ""
    # Goes after the first curve's counts, ahead of the sentence on the lines.
    cmp <- sprintf("Of the %s cases from %s 1 to %s %d of the %s%s, %s. Both curves count reports within %d days of the %s.",
                   format(nrow(s2), big.mark = ","), month.name[sm[1]], month.name[sm[2]], sm_end,
                   .seasons_label(compare_years, cfg), used, .hits_txt(hits2), cfg$cdf_max, cfg$reference_label)
    # max_delay comes from f3, whose total also counts later reports, so its day can differ.
    if (nzchar(used) && !identical(hits2[k], md))
      cmp <- paste(cmp, sprintf("The %d-day maximum delay came from reports of these seasons' cases at any delay, including reports after %d days.",
                                md, cfg$cdf_max))
    caption <- sub(lines, paste(cmp, lines), caption, fixed = TRUE)
  }
  list(plot = p, title = title, caption = caption, data = cdf,
       thresholds = data.table(target = targets, delay_days = d_hits),
       compare_data = cdf2,
       compare_thresholds = if (comparing) data.table(target = targets, delay_days = hits2))
}

# ---- Reporting delay by 7-day period, one season ---------------------------
# One curve per 7-day period ending on cfg$review_weekday, for periods ending in season with
# eventual_days_final days of reports. A curve's height is cases per day of delay, so its area
# equals the period's cases. Reports within max_delay and reports after it are smoothed
# separately, each reflected at its own edges, so the area after the dashed line equals the
# late reports exactly.
fig_delay_ridges <- function(d, cfg = CFG_EDA, year = cfg$current_year, sd_days = 1) {
  if (!requireNamespace("ggridges", quietly = TRUE))
    stop("fig_delay_ridges() needs the ggridges package. Run install.packages(\"ggridges\").")
  days <- as.integer(cfg$eventual_days_final); md <- as.integer(cfg$max_delay); wd <- as.integer(cfg$review_weekday)
  sd1  <- .season_dates(year, cfg)
  ends <- seq(sd1[1], sd1[2], by = "day")
  ends <- ends[.dow_idx(ends) == wd & ends + days <= .reports_end(cfg, max(d$report_date))]
  if (!length(ends))
    stop("fig_delay_ridges() found no 7-day period in the ", .season_label(year, cfg), " season with ",
         days, " days of reports after it.")
  x <- d[delay >= 0L & delay <= days]
  x[, period := reference_date + ((wd - .dow_idx(reference_date)) %% 7L)]
  x <- x[period %in% ends]
  cut  <- md + 0.5
  grid <- sort(unique(c(seq(0, days, by = 0.1), cut)))
  .kde <- function(v, lo, hi) {
    g <- grid[grid >= lo & grid <= hi]
    data.table(delay = g, height = if (!length(v)) 0 else
      vapply(g, function(z) sum(dnorm(z, c(v, 2 * lo - v, 2 * hi - v), sd_days)), numeric(1)))
  }
  n <- x[, .(cases = .N, late = sum(delay > md)), by = period][data.table(period = ends), on = "period"]
  n[is.na(cases), `:=`(cases = 0L, late = 0L)]
  n[, row := sprintf("%s %d (n = %d)", month.abb[data.table::month(period)], data.table::mday(period), cases)]
  grp <- c(sprintf("Days 0–%d", md), sprintf("Days %d–%d", md + 1L, days))
  ridge <- rbindlist(lapply(ends, function(e) {
    v <- x[period == e, delay]
    rbind(.kde(v[v <= md], 0, cut)[, group := grp[1]], .kde(v[v > md], cut, days)[, group := grp[2]])[, period := e]
  }))
  ridge[n, row := i.row, on = "period"]
  # Rows read from top to bottom in date order.
  ridge[, `:=`(row = factor(row, levels = rev(n$row)), group = factor(group, levels = grp))]
  # Each label sits on its curve's thin gray baseline. The outline is drawn where the curve is
  # above 0.05 cases a day, which leaves a gap between separate humps.
  p <- ggplot(ridge, aes(delay, row, height = height, group = row, fill = group)) +
    geom_hline(yintercept = seq_along(n$row), colour = "grey60", linewidth = 0.3) +
    ggridges::geom_ridgeline_gradient(scale = 0.15, colour = "black", linewidth = 0.7, min_height = 0.05) +
    geom_vline(xintercept = cut, linetype = "dashed", colour = "grey20", linewidth = 0.5) +
    scale_fill_manual(values = setNames(c("#a9c9e6", "#d9782d"), grp), name = NULL) +
    scale_x_continuous(breaks = seq(0, days, by = 7), limits = c(0, days), expand = c(0, 0)) +
    scale_y_discrete(expand = expansion(add = c(0.3, 1.2))) +
    labs(x = paste("Days from", cfg$reference_label, "to report date"), y = "7-day period ending") +
    .theme_cyc() +
    theme(panel.grid = element_blank(), legend.position = "top",
          axis.ticks.y = element_line(colour = "grey60", linewidth = 0.3), axis.ticks.length.y = unit(0.3, "cm"))
  ref_short <- sub(" date$", "", cfg$reference_label)
  title <- paste0("Delay distribution by 7-day period of ", ref_short, ", ", .season_label(year, cfg), " season")
  caption <- paste(
    sprintf("The 7-day periods end on %ss.", .weekday_name(wd)),
    sprintf("Each curve's area equals its number of cases (n), counting cases reported within %d days of the %s.",
            days, cfg$reference_label),
    sprintf("The curves are smoothed with a standard deviation of %s day%s.", format(sd_days), if (sd_days == 1) "" else "s"),
    sprintf("Orange, right of the dashed line, shows reports on days %d–%d, beyond the period estimated by the nowcast settings.", md + 1L, days))
  list(plot = p, title = title, caption = caption, data = n[, .(period, cases, late)], curves = ridge)
}

# ===========================================================================
# RUN  -- run everything above this line once, then run the steps below one at a time.
# Run Steps 1 to 4 before the season to choose season_months and max_delay, and Step 5
# after it to check the season's reporting delay. Lines starting with ## explain a step.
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

## ---- Step 5: after the current season ends -----------------------------------
## The completeness curve for that season, with every report the data cover. The curve
## shows how many cases arrive after max_delay, to set eventual_days_final, and the past
## seasons' curve for comparison. Both curves include the cases reported within cdf_max
## days of their reference date, for reference dates at least cdf_max days before the
## last report.
cfg_ps <- modifyList(CFG_EDA, list(asof = NULL))
d_ps   <- prep_cyc(dt_cyc, cfg_ps)[delay <= cfg_ps$cdf_max]
f3_ps  <- fig_completeness(d_ps, cfg_ps, years = CFG$current_year, compare_years = CFG$past_years)
f3_ps$plot; print_caption(f3_ps)
f3_ps$thresholds
f3_ps$compare_thresholds
# save_cyc_fig(paste0("completeness_by_delay_", CFG$current_year, ".png"), f3_ps$plot, width = 5, height = 3.2)
## The season's delay distribution by 7-day period. Needs the ggridges package.
f3_ridge <- fig_delay_ridges(d_ps, cfg_ps)
f3_ridge$plot; print_caption(f3_ridge)
f3_ridge$data                 # cases and late reports (after max_delay) per period
# save_cyc_fig(paste0("delay_by_period_", CFG$current_year, ".png"), f3_ridge$plot, width = 6.5, height = 8.5)

