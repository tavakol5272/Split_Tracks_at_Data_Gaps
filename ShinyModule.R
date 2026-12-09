library("shiny")
library("move2")
library("sf")
library("dplyr")
library("ggplot2")

# to display messages to the user in the log file of the App in MoveApps
# one can use the logger functions of the MoveApps SDK:
# logger.fatal(), logger.error(), logger.warn(), logger.info(), logger.debug(), logger.trace()

## =====================================================================
## Helper functions
## =====================================================================

ALL_TRACKS     <- "All tracks"  # dropdown entry that shows all tracks together
SCHED_TOL_MIN  <- 60            # scheduled gaps: tolerance for start time of day and length (minutes)
SCHED_MIN_PROP <- 0.5           # scheduled gaps: minimum share of tracking days with this gap
SCHED_MAX_PATTERNS <- 3         # scheduled gaps: maximum number of daily patterns per track
GAP_WINDOW_H   <- 48            # hours shown before and after a selected gap (default)
GAP_WINDOW_CHOICES <- c("24 hours" = 24, "48 hours" = 48, "7 days" = 168, "1 month (30 days)" = 720)  # window selector
BURST_MAX_S    <- 60            # time lags shorter than this can be fixes within one burst (seconds)
BURST_MIN_PER_DAY <- 6          # bursts: at least this many longer lags per day on average
WARN_RES_FACTOR <- 5            # warn if the gap length is less than this many times the resolution
CURVE_POINTS    <- 60           # number of gap lengths evaluated for the threshold curve
PLOT_TEXT_SIZE  <- 16           # base font size of the plots (axis text, titles, legends)
# time units of the gap settings, in hours (a month is counted as 30 days)
UNIT_H <- c(seconds = 1 / 3600, minutes = 1 / 60, hours = 1, days = 24, weeks = 24 * 7, months = 24 * 30)
UNIT_LABELS <- c("seconds" = "seconds", "minutes" = "minutes", "hours" = "hours", "days" = "days",
                 "weeks" = "weeks", "months (30 days)" = "months")

# value + unit -> hours; NULL while the inputs do not exist yet, NA if the value is empty
to_hours <- function(value, unit) {
  if (is.null(value) || is.null(unit) || !unit %in% names(UNIT_H)) return(NULL)
  if (!is.numeric(value) || length(value) != 1 || is.na(value)) return(NA_real_)
  value * UNIT_H[[unit]]
}

# Start value of the gap length, from the data: the largest suggested gap length
# of all tracks, at least WARN_RES_FACTOR x the coarsest resolution, rounded to
# 2 digits in a readable unit. Returns list(value, unit), or NULL if not possible.
default_gap <- function(tstats) {
  h <- suppressWarnings(max(c(tstats$suggested_s, WARN_RES_FACTOR * tstats$res_s), na.rm = TRUE)) / 3600
  if (!is.finite(h) || h <= 0) return(NULL)
  unit <- if (h < 1) "minutes" else if (h < 48) "hours" else if (h < 24 * 14) "days" else
    if (h < 24 * 60) "weeks" else "months"
  list(value = signif(h / UNIT_H[[unit]], 2), unit = unit)
}

# Per-location table with the time lag and distance to the next location of
# the same track. It does not depend on the settings, so it is calculated once.
base_table <- function(data) {
  dplyr::tibble(
    row    = seq_len(nrow(data)),
    track  = as.character(mt_track_id(data)),
    time   = mt_time(data),
    lag_s  = as.numeric(units::set_units(mt_time_lags(data), "s")),  # NA for last location of a track
    dist_m = as.numeric(units::set_units(mt_distance(data), "m"))
  )
}

# Resolution of one track (seconds), a rule of thumb, not a published method.
# If most time lags are shorter than BURST_MAX_S and the longer lags occur at
# least BURST_MIN_PER_DAY times per day, the track is recorded in bursts: the
# resolution is the median time between bursts and the burst interval is the
# median lag within bursts. Otherwise the resolution is the median time lag.
estimate_resolution <- function(lag_s, span_days) {
  l <- lag_s[!is.na(lag_s) & lag_s > 0]
  if (length(l) == 0) return(c(res = NA_real_, burst = NA_real_))
  short <- l < BURST_MAX_S
  if (mean(short) >= 0.5 && sum(!short) >= BURST_MIN_PER_DAY * max(span_days, 1)) {
    c(res = stats::median(l[!short]), burst = stats::median(l[short]))
  } else {
    c(res = stats::median(l), burst = NA_real_)
  }
}

# Suggested threshold (seconds), a rule of thumb, not a published method:
# among the time lags at or above the resolution, look on a log scale for the
# widest empty stretch between consecutive values and take its middle.
suggest_threshold <- function(lag_s, res_s = NA_real_) {
  l <- lag_s[!is.na(lag_s) & lag_s > 0]
  if (length(l) < 3) return(NA_real_)
  if (is.na(res_s)) res_s <- stats::median(l)
  v <- sort(unique(log10(l[l >= res_s])))
  if (length(v) < 2) return(NA_real_)
  d <- diff(v)
  i <- which.max(d)
  10^(v[i] + d[i] / 2)
}

# Per-track statistics that do not depend on the settings
base_track_stats <- function(pts) {
  pts %>%
    group_by(track) %>%
    summarise(
      n_locs  = n(),
      start   = min(time),
      end     = max(time),
      res_s   = estimate_resolution(lag_s, as.numeric(difftime(end, start, units = "days")))[["res"]],
      burst_s = estimate_resolution(lag_s, as.numeric(difftime(end, start, units = "days")))[["burst"]],
      suggested_s = suggest_threshold(lag_s, res_s),
      .groups = "drop"
    )
}

# Resolution as readable text, e.g. "5 min (bursts of 1 s)"
format_resolution <- function(res_s, burst_s) {
  out <- vapply(res_s / 3600, format_duration, character(1))
  b <- !is.na(burst_s)
  out[b] <- paste0(out[b], " (bursts of ", vapply(burst_s[b] / 3600, format_duration, character(1)), ")")
  out
}

# Scheduled gaps of one track: gaps with a similar start time of day (UTC) and
# a similar length, found on at least SCHED_MIN_PROP of the tracking days.
# Several patterns per track are possible (e.g. a shorter break in the evening
# and the night-time switch-off): the most common pattern is found first, its
# gaps are removed, and the search is repeated on the remaining gaps, up to
# SCHED_MAX_PATTERNS times. Returns the pattern number of each location
# (1 = most common pattern), 0 if its gap is not scheduled.
find_scheduled <- function(time, lag_s, candidate, span_days,
                           tol_min = SCHED_TOL_MIN, min_prop = SCHED_MIN_PROP,
                           max_patterns = SCHED_MAX_PATTERNS) {
  out <- integer(length(time))
  remaining <- candidate & !is.na(lag_s)
  for (k in seq_len(max_patterns)) {
    idx <- which(remaining)
    if (length(idx) < 2) break
    tod <- (as.numeric(time[idx]) %% 86400) / 60   # start time of day in minutes (UTC)
    dur <- lag_s[idx] / 60                          # gap length in minutes
    key <- paste(floor(tod / tol_min), floor(dur / tol_min))
    top <- names(which.max(table(key)))
    ref_tod <- stats::median(tod[key == top])
    ref_dur <- stats::median(dur[key == top])
    dtod <- abs(tod - ref_tod)
    dtod <- pmin(dtod, 1440 - dtod)                 # wraps around midnight
    match <- dtod <= tol_min & abs(dur - ref_dur) <= tol_min
    n_days <- length(unique(as.Date(time[idx][match], tz = "UTC")))
    # the most common remaining pattern is not regular enough: stop searching
    if (n_days / max(span_days, 1) < min_prop) break
    out[idx[match]] <- k
    remaining[idx[match]] <- FALSE
  }
  out
}

# TRUE if a numeric setting is filled in (an empty numericInput gives NA)
is_set <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x)

# Check the settings; returns a vector of problems (empty if all is fine).
# The numeric settings may be left empty; only filled-in values are checked.
check_settings <- function(s) {
  msg <- character(0)
  if (is_set(s$gap_h) && s$gap_h <= 0) msg <- c(msg, "The gap length must be larger than 0.")
  if (is_set(s$min_seg_n) && s$min_seg_n < 1) msg <- c(msg, "The minimum number of locations must be 1 or larger.")
  msg
}

# Find the gaps and segments for the given settings
detect_gaps <- function(pts, tstats, s) {
  # one gap length for all tracks; flag tracks where it is close to their resolution.
  # Empty gap length: no splitting
  gap_s <- if (is_set(s$gap_h)) s$gap_h * 3600 else Inf
  tstats <- tstats %>%
    mutate(threshold_s   = gap_s,
           close_to_res  = !is.na(res_s) & threshold_s < WARN_RES_FACTOR * res_s)

  pts <- pts %>%
    left_join(select(tstats, track, threshold_s), by = "track") %>%
    mutate(long = !is.na(lag_s) & lag_s > threshold_s) %>%
    group_by(track) %>%
    mutate(sched_pattern = find_scheduled(time, lag_s, long,
                                          as.numeric(difftime(max(time), min(time), units = "days")))) %>%
    ungroup() %>%
    mutate(
      scheduled = sched_pattern > 0,
      split_after = long & !(scheduled & isTRUE(s$ignore_scheduled)),
      gap_type = case_when(
        long & scheduled & isTRUE(s$ignore_scheduled) ~ "scheduled (no split)",
        long & scheduled                              ~ "split (scheduled)",
        long                                          ~ "split",
        TRUE                                          ~ "no gap"
      )
    ) %>%
    group_by(track) %>%
    mutate(
      new_seg      = lag(split_after, default = FALSE),
      segment_nr   = 1L + cumsum(new_seg)
    ) %>%
    group_by(track, segment_nr) %>%
    mutate(segment_n_locs = n()) %>%
    # segment numbers padded with zeros to the width each track needs (seg01 ... seg18),
    # so that alphabetical order is the same as time order
    group_by(track) %>%
    mutate(segment_track_id = paste0(track, "_seg",
                                     formatC(segment_nr, width = nchar(max(segment_nr)), flag = "0"))) %>%
    ungroup() %>%
    mutate(segment_small = if (is_set(s$min_seg_n)) segment_n_locs < s$min_seg_n else FALSE)

  # all gaps longer than the gap length (also scheduled gaps that do not split);
  # used internally for the counts and the plots
  all_gaps <- pts %>%
    filter(gap_type != "no gap") %>%
    transmute(gap_type, sched_pattern, row, track,
              gap_start = time, gap_end = time + lag_s,
              duration_h = lag_s / 3600, distance_m = dist_m)

  # gap list shown in the App and downloaded: only the gaps at which a track is split
  gap_list <- all_gaps %>%
    filter(gap_type != "scheduled (no split)") %>%
    select(-sched_pattern) %>%
    mutate(gap_id = row_number(), .before = 1)

  segment_table <- pts %>%
    group_by(segment_track_id, original_track_id = track, segment_nr) %>%
    summarise(start = min(time), end = max(time), n_locs = n(),
              small = first(segment_small), .groups = "drop")

  gap_counts <- all_gaps %>%
    group_by(track) %>%
    summarise(n_gaps         = n(),
              n_split        = sum(gap_type != "scheduled (no split)"),
              n_scheduled    = sum(gap_type %in% c("scheduled (no split)", "split (scheduled)")),
              shortest_gap_h = if (n() > 0) min(duration_h) else NA_real_,
              longest_gap_h  = if (n() > 0) max(duration_h) else NA_real_,
              .groups = "drop")

  seg_counts <- segment_table %>%
    group_by(track = original_track_id) %>%
    summarise(n_segments = n(), n_small = sum(small), .groups = "drop")

  track_summary <- tstats %>%
    mutate(resolution_h     = res_s / 3600,
           burst_interval_h = burst_s / 3600,
           suggested_h      = suggested_s / 3600,
           threshold_h      = ifelse(is.finite(threshold_s), threshold_s / 3600, NA_real_)) %>%
    left_join(gap_counts, by = "track") %>%
    left_join(seg_counts, by = "track") %>%
    mutate(across(c(n_gaps, n_split, n_scheduled), ~ coalesce(.x, 0L))) %>%
    select(track, n_locs, start, end, resolution_h, burst_interval_h, suggested_h, threshold_h,
           close_to_res, n_gaps, n_split, n_scheduled, shortest_gap_h, longest_gap_h,
           n_segments, n_small)

  list(pts = pts, track_stats = tstats, track_summary = track_summary,
       gap_list = gap_list, all_gaps = all_gaps, segment_table = segment_table)
}

# Build the output move2 object. Location data: only the new track id
# (segment_track_id) is added; the original track id column is kept. Track data:
# the attributes of the original track are copied to every segment, and
# segment_small (TRUE/FALSE) is added. No location is removed or reordered.
apply_split <- function(data, pts) {
  out <- data
  if (mt_track_id_column(out) == "segment_track_id") {
    # the data were already split before: keep the column name, replace the ids
    out <- mt_set_track_id(out, pts$segment_track_id)
  } else {
    td <- mt_track_data(out)
    if ("segment_track_id" %in% names(td)) {
      names(td)[names(td) == "segment_track_id"] <- "segment_track_id_previous"
      out <- mt_set_track_data(out, td)
      logger.warn("The track data column 'segment_track_id' was renamed to 'segment_track_id_previous'.")
    }
    out$segment_track_id <- pts$segment_track_id
    # mt_set_track_id() copies the track attributes of the original track to every segment
    out <- mt_set_track_id(out, "segment_track_id")
  }
  # one value per segment in the track data
  small <- dplyr::distinct(pts, segment_track_id, segment_small)
  td <- mt_track_data(out)
  if ("segment_small" %in% names(td)) logger.warn("The track data column 'segment_small' is overwritten.")
  td$segment_small <- small$segment_small[match(as.character(td[[mt_track_id_column(out)]]),
                                                small$segment_track_id)]
  mt_set_track_data(out, td)
}

# Format POSIXct columns in UTC and round numbers, for tables and CSV files
format_table <- function(df, digits = NULL) {
  for (i in names(df)) {
    if (inherits(df[[i]], "POSIXct")) df[[i]] <- format(df[[i]], "%Y-%m-%d %H:%M:%S", tz = "UTC")
    if (!is.null(digits) && is.double(df[[i]])) df[[i]] <- round(df[[i]], digits)
  }
  as.data.frame(df)
}

# readable labels for log time axes (values in hours)
time_breaks_h <- c(1 / 3600, 10 / 3600, 1 / 60, 10 / 60, 1, 6, 24, 24 * 7, 24 * 30, 24 * 365)
time_labels   <- c("1 s", "10 s", "1 min", "10 min", "1 h", "6 h", "1 day", "1 week", "30 days", "1 year")
# finer labelled breaks, used for the wide x axis of the threshold curve
time_breaks_fine_h <- c(1 / 3600, 10 / 3600, 1 / 60, 5 / 60, 15 / 60, 0.5, 1, 2, 6, 12, 24, 48,
                        24 * 7, 24 * 14, 24 * 30, 24 * 91, 24 * 365)
time_labels_fine   <- c("1 s", "10 s", "1 min", "5 min", "15 min", "30 min", "1 h", "2 h", "6 h", "12 h",
                        "1 day", "2 days", "1 week", "2 weeks", "30 days", "3 months", "1 year")
# unlabelled grid lines in between
time_minor_h <- c(c(2, 5, 30) / 3600, c(2, 3, 10, 20, 45) / 60, 3, 4, 8, 18, 24 * c(3, 4, 5, 10, 20, 60, 180))
scale_time_log10 <- function(axis = "x", fine = FALSE) {
  f <- if (axis == "x") scale_x_log10 else scale_y_log10
  if (fine) f(breaks = time_breaks_fine_h, labels = time_labels_fine, minor_breaks = time_minor_h)
  else f(breaks = time_breaks_h, labels = time_labels,
         minor_breaks = sort(c(time_minor_h, setdiff(time_breaks_fine_h, time_breaks_h))))
}

# a duration in hours as readable text, e.g. "45 s", "12 min", "3 h", "30 days"
format_duration <- function(h) {
  if (is.null(h) || length(h) == 0 || is.na(h)) return("not available")
  if (h < 1 / 60) return(paste(signif(h * 3600, 2), "s"))
  if (h < 1)      return(paste(signif(h * 60, 2), "min"))
  if (h < 48)     return(paste(signif(h, 2), "h"))
  paste(signif(h / 24, 3), "days")
}

# Short version of the per-track summary for the screen (the CSV keeps all columns)
short_overview <- function(ts) {
  dur <- function(h) vapply(h, format_duration, character(1))
  data.frame(
    "Track"                 = ts$track,
    "Resolution"            = format_resolution(ts$resolution_h * 3600, ts$burst_interval_h * 3600),
    "Suggested gap length"  = dur(ts$suggested_h),
    "Splitting gaps"        = ts$n_split,
    "Scheduled gaps"        = ts$n_scheduled,
    "Segments (small)"      = paste0(ts$n_segments, " (", ts$n_small, ")"),
    "Check"                 = ifelse(ts$close_to_res,
                                     paste0("gap length < ", WARN_RES_FACTOR, " x resolution"), "ok"),
    check.names = FALSE
  )
}

# Number of segments for a range of possible gap lengths (the threshold curve).
# Uses the same rules as detect_gaps(): scheduled gaps do not split if
# ignore_scheduled is set.
threshold_curve <- function(pts, tstats, tracks, s, n = CURVE_POINTS) {
  d  <- filter(pts, track %in% tracks, !is.na(lag_s), lag_s > 0)
  ts <- filter(tstats, track %in% tracks)
  if (nrow(d) == 0) return(NULL)
  lo <- suppressWarnings(min(ts$res_s, na.rm = TRUE))
  if (!is.finite(lo)) lo <- min(d$lag_s)
  hi <- max(d$lag_s) * 1.05
  if (hi <= lo) return(NULL)
  grid  <- 10^seq(log10(lo), log10(hi), length.out = n)
  span  <- setNames(as.numeric(difftime(ts$end, ts$start, units = "days")), ts$track)
  by_track <- split(d[, c("time", "lag_s")], d$track)
  segs <- vapply(grid, function(x) {
    sum(vapply(names(by_track), function(t) {
      l <- by_track[[t]]$lag_s
      cand    <- l > x
      n_split <- sum(cand)
      if (isTRUE(s$ignore_scheduled) && sum(cand) >= 2) {
        n_split <- n_split - sum(find_scheduled(by_track[[t]]$time[cand], l[cand],
                                                rep(TRUE, sum(cand)), span[[t]]) > 0)
      }
      1 + n_split
    }, numeric(1)))
  }, numeric(1))
  data.frame(x_h = grid / 3600, segments = segs)
}

# Resolution of the shown tracks as text: one value, or the range
resolution_text <- function(ts) {
  txt <- unique(format_resolution(ts$res_s, ts$burst_s))
  if (length(txt) > 1) {
    rng <- range(ts$res_s, na.rm = TRUE) / 3600
    txt <- paste(format_duration(rng[1]), "to", format_duration(rng[2]), "(differs per track)")
  }
  txt
}

# Plot of the threshold curve: how many segments for each possible gap length
# cd_alt (optional): the curve if scheduled gaps were split, shown when they are not split
plot_threshold_curve <- function(cd, res, tracks, s, cd_alt = NULL) {
  if (is.null(cd)) {
    return(ggplot() + annotate("text", x = 0, y = 0, label = "No time lags to show.", size = PLOT_TEXT_SIZE / 3) + theme_void())
  }
  one   <- length(tracks) == 1
  ts    <- filter(res$track_stats, track %in% tracks)
  n_now <- sum(filter(res$track_summary, track %in% tracks)$n_segments)
  close <- WARN_RES_FACTOR * min(ts$res_s, na.rm = TRUE) / 3600
  sched <- filter(res$all_gaps, track %in% tracks,
                  gap_type %in% c("scheduled (no split)", "split (scheduled)"))
  show_alt <- nrow(sched) > 0 && !is.null(cd_alt)
  y_all <- c(cd$segments, if (show_alt) cd_alt$segments)
  y_lo  <- min(y_all) * 0.9
  y_hi  <- max(y_all) * 1.1

  # legend entries: lines (colour + line type) and areas (fill)
  ln  <- legend_lines()
  ar  <- legend_areas()
  lab_curve <- "Number of segments with your settings"
  ln$add(lab_curve, "grey15", "solid")
  areas <- data.frame(xmin = min(cd$x_h), xmax = close, ymin = y_lo, ymax = y_hi,
                      lab = paste0("Less than ", WARN_RES_FACTOR, " x the resolution (avoid)"))
  ar$add(areas$lab, "grey40", 0.12)
  if (nrow(sched) > 0) {
    # one band per range of scheduled gap lengths: the ranges of the patterns
    # (per track) are merged where they overlap, so e.g. an evening break of 1 h
    # and a night-time switch-off of 6 h give two separate bands.
    # Bands are widened a little so a narrow range stays visible.
    pr <- sched %>%
      group_by(track, sched_pattern) %>%
      summarise(lo = min(duration_h) / 1.04, hi = max(duration_h) * 1.04, .groups = "drop") %>%
      arrange(lo)
    band <- cumsum(c(1, pr$lo[-1] > cummax(pr$hi)[-nrow(pr)]))
    bands <- pr %>%
      mutate(band = band) %>%
      group_by(band) %>%
      summarise(xmin = min(lo), xmax = max(hi), .groups = "drop")
    len <- vapply(seq_len(nrow(bands)), function(i) {
      d <- sched$duration_h[sched$duration_h >= bands$xmin[i] & sched$duration_h <= bands$xmax[i]]
      rng <- range(d)
      if (diff(rng) < 0.05 * rng[1]) format_duration(rng[1])
      else paste(format_duration(rng[1]), "to", format_duration(rng[2]))
    }, character(1))
    lab <- paste0(nrow(sched), " scheduled gaps (", paste(len, collapse = "; "), "), ",
                  if (isTRUE(s$ignore_scheduled)) "not split" else "split")
    areas <- rbind(areas, data.frame(xmin = bands$xmin, xmax = bands$xmax,
                                     ymin = y_lo, ymax = y_hi, lab = lab))
    ar$add(lab, "#0072B2", 0.2)
  }
  vl <- data.frame(x = numeric(0), lab = character(0))
  if (is_set(s$gap_h)) {
    lab <- paste0("Your gap length (", format_duration(s$gap_h), ") -> ", n_now,
                  if (n_now == 1) " segment" else " segments")
    vl <- rbind(vl, data.frame(x = s$gap_h, lab = lab)); ln$add(lab, "red", "solid")
  }
  if (one && !is.na(ts$suggested_s)) {
    lab <- paste0("Suggested gap length (", format_duration(ts$suggested_s / 3600), ")")
    vl <- rbind(vl, data.frame(x = ts$suggested_s / 3600, lab = lab)); ln$add(lab, "black", "dashed")
  }
  lab_alt <- "Number of segments if the scheduled gaps were split"
  if (show_alt) ln$add(lab_alt, "#0072B2", "longdash")

  p <- ggplot(cd, aes(x_h, segments)) +
    geom_rect(data = areas, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = lab),
              inherit.aes = FALSE)
  if (show_alt) {
    p <- p + geom_step(data = mutate(cd_alt, lab = lab_alt), aes(colour = lab, linetype = lab), linewidth = 0.8)
  }
  p <- p +
    geom_step(data = mutate(cd, lab = lab_curve), aes(colour = lab, linetype = lab), linewidth = 0.9) +
    geom_vline(data = vl, aes(xintercept = x, colour = lab, linetype = lab), linewidth = 0.8,
               key_glyph = "path") +
    ln$scales() + ar$scale() +
    scale_time_log10("x", fine = TRUE) +
    scale_y_log10(labels = function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE),
                  minor_breaks = as.vector(c(2, 3, 5) %o% 10^(0:7))) +
    plot_theme()
  cap <- if (is_set(s$gap_h)) "Flat parts of the black line are safe choices: every value there gives the same result."
         else "No gap length set yet: choose one from a flat part of the black line."
  p + labs(x = "Split at gaps longer than (log scale)", y = "Number of segments (log scale)",
           title = paste0(if (one) tracks else ALL_TRACKS, "  -  resolution: ", resolution_text(ts)),
           caption = cap)
}

# Helpers to build legends with a fixed order: lines (colour + line type, merged
# into one legend) and areas (fill colour with transparency)
legend_lines <- function() {
  e <- new.env(); e$lab <- character(0); e$col <- character(0); e$lty <- character(0)
  list(add = function(lab, col, lty) { e$lab <- c(e$lab, lab); e$col <- c(e$col, col); e$lty <- c(e$lty, lty) },
       scales = function() list(
         scale_colour_manual(values = setNames(e$col, e$lab), breaks = e$lab, name = NULL),
         scale_linetype_manual(values = setNames(e$lty, e$lab), breaks = e$lab, name = NULL),
         guides(colour = guide_legend(order = 1, ncol = 2, byrow = TRUE),
                linetype = guide_legend(order = 1, ncol = 2, byrow = TRUE))))
}
legend_areas <- function() {
  e <- new.env(); e$lab <- character(0); e$col <- character(0)
  list(add = function(lab, col, alpha) {
         e$lab <- c(e$lab, lab); e$col <- c(e$col, grDevices::adjustcolor(col, alpha.f = alpha)) },
       scale = function() list(
         scale_fill_manual(values = setNames(e$col, e$lab), breaks = e$lab, name = NULL),
         guides(fill = guide_legend(order = 2, ncol = 2, byrow = TRUE))))
}

# Common look of all plots: larger text, axis labels about as large as the other text
plot_theme <- function() {
  theme_bw(base_size = PLOT_TEXT_SIZE) +
    theme(axis.text = element_text(size = rel(0.95), colour = "grey20"),
          plot.title = element_text(face = "bold"),
          # legends and explanations below the plot, left-aligned like the title
          legend.position = "bottom",
          legend.justification = "left",
          legend.box = "vertical",
          legend.box.just = "left",
          legend.location = "plot",
          legend.text = element_text(size = rel(0.95)),
          legend.key.width = unit(2.5, "lines"),
          legend.margin = margin(t = 0, b = 0),
          legend.spacing.y = unit(2, "pt"),
          plot.caption = element_text(hjust = 0, size = rel(0.95), colour = "grey20",
                                      margin = margin(t = 6)),
          plot.caption.position = "plot",
          panel.grid.major = element_line(colour = "grey80"),
          panel.grid.minor = element_line(colour = "grey92"))
}

gap_colours <- c("no gap" = "grey70", "split" = "#D55E00",
                 "split (scheduled)" = "#E69F00", "scheduled (no split)" = "#0072B2")

# Histogram of all time lags of the shown tracks (log x axis), coloured by gap type.
# Bars are stacked in counts and then drawn on a log(1 + count) axis, so single
# rare gaps stay visible next to thousands of normal time lags.
HIST_BINS <- 60
plot_lag_hist <- function(res, tracks, s) {
  d <- filter(res$pts, track %in% tracks, !is.na(lag_s), lag_s > 0)
  if (nrow(d) == 0) {
    return(ggplot() + annotate("text", x = 0, y = 0, label = "No time lags to show.", size = PLOT_TEXT_SIZE / 3) + theme_void())
  }
  lx    <- log10(d$lag_s / 3600)
  edges <- seq(min(lx) - 1e-9, max(lx) + 1e-9, length.out = HIST_BINS + 1)
  types <- names(gap_colours)
  b <- d %>%
    mutate(bin = findInterval(lx, edges, rightmost.closed = TRUE),
           gap_type = factor(gap_type, levels = types)) %>%
    count(bin, gap_type) %>%
    arrange(bin, gap_type) %>%
    group_by(bin) %>%
    mutate(ymax = cumsum(n), ymin = ymax - n) %>%
    ungroup() %>%
    mutate(xmin = 10^edges[bin], xmax = 10^edges[bin + 1])

  one <- length(tracks) == 1
  ts  <- filter(res$track_summary, track %in% tracks)
  gl  <- filter(res$all_gaps, track %in% tracks)
  n_sched_ns <- sum(gl$gap_type == "scheduled (no split)")
  y_max <- max(b$ymax)
  p <- ggplot(b) +
    geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = gap_type),
              colour = "white", linewidth = 0.2) +
    scale_fill_manual(values = gap_colours, drop = TRUE, name = NULL) +
    guides(fill = guide_legend(order = 2)) +
    scale_time_log10("x", fine = TRUE) +
    scale_y_continuous(trans = "log1p",
                       breaks = c(0, 1, 10, 100, 1000, 1e4, 1e5, 1e6)[c(0, 1, 10, 100, 1000, 1e4, 1e5, 1e6) <= y_max * 1.5],
                       labels = function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)) +
    plot_theme()
  ln <- legend_lines()
  vl <- data.frame(x = numeric(0), lab = character(0))
  if (is_set(s$gap_h)) {
    n_seg <- sum(ts$n_segments)
    lab <- paste0("Your gap length (", format_duration(s$gap_h), "): ", nrow(gl),
                  if (nrow(gl) == 1) " gap is longer -> " else " gaps are longer -> ",
                  n_seg, if (n_seg == 1) " segment" else " segments",
                  if (n_sched_ns > 0) paste0(" (", n_sched_ns, " scheduled gaps not split)"))
    vl <- rbind(vl, data.frame(x = s$gap_h, lab = lab)); ln$add(lab, "red", "solid")
  }
  if (one && !is.na(ts$suggested_h)) {
    lab <- paste0("Suggested gap length (", format_duration(ts$suggested_h), ")")
    vl <- rbind(vl, data.frame(x = ts$suggested_h, lab = lab)); ln$add(lab, "black", "dashed")
  }
  if (nrow(vl) > 0) {
    p <- p + geom_vline(data = vl, aes(xintercept = x, colour = lab, linetype = lab),
                        linewidth = 0.8, key_glyph = "path") + ln$scales()
  }
  cap <- paste0(if (!is_set(s$gap_h)) "No gap length set yet. ",
                "The large group of bars on the left is the normal sampling. ",
                "A good gap length lies in an empty space to the right of it.")
  p + labs(x = "Time to next location (log scale)", y = "Number of time lags (log scale)",
           title = paste0(if (one) tracks else ALL_TRACKS, "  -  resolution: ",
                          resolution_text(filter(res$track_stats, track %in% tracks))),
           caption = cap)
}

# Timeline of the segments of the shown tracks
plot_timeline <- function(res, tracks, s = NULL) {
  seg <- filter(res$segment_table, original_track_id %in% tracks) %>%
    mutate(original_track_id = factor(original_track_id, levels = rev(tracks)),
           # alternating blue shades; small segments in red
           col = ifelse(small, "small", as.character(segment_nr %% 2)))
  sch <- filter(res$all_gaps, track %in% tracks,
                gap_type %in% c("scheduled (no split)", "split (scheduled)")) %>%
    mutate(track = factor(track, levels = rev(tracks)))
  n_small <- sum(seg$small)
  # legend: one entry for the (alternating) segments, one for small segments
  lab_small <- paste0(n_small, " small segment", if (n_small != 1) "s",
                      if (!is.null(s) && is_set(s$min_seg_n)) paste0(" (< ", s$min_seg_n, " locations)"))
  col_breaks <- c("0", if (n_small > 0) "small")
  col_labels <- c("Segment (colours alternate)", if (n_small > 0) lab_small)
  p <- ggplot(seg) +
    geom_segment(aes(x = start, xend = end, y = original_track_id, yend = original_track_id,
                     colour = col), linewidth = 4, key_glyph = "path") +
    # small segments are often very short in time: a larger dot keeps them visible
    geom_point(aes(x = start, y = original_track_id, colour = col), size = ifelse(seg$small, 3.5, 2),
               show.legend = FALSE) +
    scale_colour_manual(values = c("0" = "#0072B2", "1" = "#56B4E9", "small" = "#D7191C"),
                        breaks = col_breaks, labels = col_labels, name = NULL) +
    guides(colour = guide_legend(order = 1, override.aes = list(linewidth = 3)))
  if (nrow(sch) > 0) {
    p <- p + geom_point(data = sch, aes(x = gap_start, y = track, shape = "Scheduled gap"),
                        size = 4, colour = "grey30") +
      scale_shape_manual(values = c("Scheduled gap" = "|"), name = NULL) +
      guides(shape = guide_legend(order = 2))
  }
  p + labs(x = "Time (UTC)", y = NULL, title = "Segments",
           caption = paste0("Each colour change is a split. ",
                            "Many short pieces or red dots: the gap length is probably too small.")) +
    plot_theme() +
    theme(legend.box = "horizontal")
}

# Time lags around one gap
plot_gap_lags <- function(res, g, window_h = GAP_WINDOW_H) {
  d <- filter(res$pts, track == g$track, !is.na(lag_s), lag_s > 0,
              time >= g$gap_start - window_h * 3600, time <= g$gap_end + window_h * 3600)
  # tracks recorded in bursts: the lags within a burst (shorter than BURST_MAX_S)
  # are left out, otherwise they fill most of the plot and hide the gaps
  bursts <- !is.na(filter(res$track_stats, track == g$track)$burst_s[1])
  n_burst <- 0
  if (bursts) {
    in_burst <- d$lag_s < BURST_MAX_S & d$gap_type == "no gap"   # gaps are always kept
    n_burst <- sum(in_burst)
    d <- d[!in_burst, ]
  }
  cap <- if (n_burst > 0)
    paste0(n_burst, " time lags within bursts (shorter than ", format_duration(BURST_MAX_S / 3600),
           ") are not shown.")
  # date of the selected gap: as a label at the top of the shaded area and in the subtitle
  fmt <- function(t) format(t, "%Y-%m-%d %H:%M", tz = "UTC")
  y_lo <- min(d$lag_s) / 3600 / 2
  y_hi <- max(d$lag_s) / 3600 * 4   # room above the largest lag for the date label
  sub <- sprintf("Selected gap: %s to %s UTC (%s, %s)", fmt(g$gap_start), fmt(g$gap_end),
                 format_duration(g$duration_h), g$gap_type)
  ggplot(d, aes(time, lag_s / 3600)) +
    annotate("rect", xmin = g$gap_start, xmax = g$gap_end, ymin = y_lo, ymax = y_hi,
             alpha = 0.15, fill = "red") +
    geom_line(colour = "#9ECAE1", linewidth = 0.5) +   # light blue, so the points stand out
    # the gaps (all types except "no gap") are drawn larger so they stand out
    geom_point(aes(colour = gap_type), size = ifelse(d$gap_type == "no gap", 1.5, 4.5)) +
    # drawn after the points, so it stays readable
    annotate("label", x = g$gap_start, y = y_hi, label = fmt(g$gap_start), vjust = 1,
             size = PLOT_TEXT_SIZE / 3.5, colour = "#B2182B", fill = "white") +
    scale_colour_manual(values = gap_colours) +
    guides(colour = guide_legend(override.aes = list(size = 4))) +
    scale_time_log10("y") +
    labs(x = "Time (UTC)", y = "Time to next location (log scale)", colour = "Gap type",
         title = sprintf("%s: time lags %s before and after the selected gap (shaded)",
                         g$track, format_duration(window_h)),
         subtitle = sub, caption = cap) +
    plot_theme()
}

## =====================================================================
## User interface
## =====================================================================

shinyModuleUserInterface <- function(id, label) {
  # all IDs of UI functions need to be wrapped in ns()
  ns <- NS(id)
  tagList(
    titlePanel("Split Tracks at Data Gaps"),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        h4("Gap threshold"),
        tags$label("Split at gaps longer than"),
        fluidRow(
          column(5, numericInput(ns("gap_value"), NULL, value = NA, min = 0)),
          column(7, selectInput(ns("gap_unit"), NULL, choices = UNIT_LABELS, selected = "hours"))
        ),
        helpText("The start value is calculated from the data. Use the plots in the 'Plots' tab to check it. Empty: the tracks are not split by gap length."),
        checkboxInput(ns("ignore_scheduled"), "Do not split at scheduled (repeating, e.g. night-time) gaps",
                      value = TRUE),
        hr(),
        h4("Small segments"),
        numericInput(ns("min_seg_n"), "Flag segments with fewer locations than (empty = no flag)",
                     value = 5, min = 1, step = 1),
        hr(),
        actionButton(ns("apply"), "Apply Changes", class = "btn-primary btn-block"),
        uiOutput(ns("apply_msg")),
        hr(),
        h4("Download"),
        div(style = "display: flex; flex-wrap: wrap; gap: 6px;",
            downloadButton(ns("dl_overview"), "Overview (CSV)", class = "btn-sm"),
            downloadButton(ns("dl_gaps"), "Gap list (CSV)", class = "btn-sm"))
      ),
      mainPanel(
        width = 9,
        uiOutput(ns("track_ui")),
        tabsetPanel(
          id = ns("tabs"),
          tabPanel("Overview", br(),
                   helpText("One row per track. The 'Overview table (CSV)' download contains more columns."),
                   shinycssloaders::withSpinner(DT::DTOutput(ns("overview_table")))),
          tabPanel("Gaps", br(),
                   h4("Gap list"),
                   p(style = "font-weight: bold; color: #0072B2;",
                     "The plot below the table shows the time lags around the selected gap (the first gap by default). Click another row to show that gap."),
                   shinycssloaders::withSpinner(DT::DTOutput(ns("gap_table"))),
                   uiOutput(ns("gap_plot_ui"))),
          tabPanel("Plots", br(),
                   div(style = "font-size: 17px;",
                       tags$style(HTML(paste0("#", ns("plot_type"), " input[type=radio] { transform: scale(1.3); margin-right: 6px; }"))),
                       radioButtons(ns("plot_type"), NULL, inline = FALSE, selected = "hist",
                                    choices = c("Histogram of time lags" = "hist",
                                                "Number of segments per gap length" = "curve"))),
                   shinycssloaders::withSpinner(plotOutput(ns("gap_len_plot"), height = "62vh")),
                   hr(),
                   shinycssloaders::withSpinner(plotOutput(ns("timeline_plot"), height = "auto"),
                                                proxy.height = "250px"))
        )
      )
    )
  )
}

## =====================================================================
## Server
## =====================================================================

# The parameter "data" is reserved for the data object passed on from the previous app
shinyModule <- function(input, output, session, data) {
  # all IDs of UI functions need to be wrapped in ns()
  ns <- session$ns

  if (!inherits(mt_time(data), "POSIXct")) {
    stop("The timestamps of the input data must be date-times (POSIXct).")
  }
  if (!mt_is_time_ordered(data)) {
    stop("The locations must be ordered by track and time. The App does not reorder data.")
  }

  # calculated once: time lags, distances and per-track statistics
  pts0      <- base_table(data)
  tstats0   <- base_track_stats(pts0)
  track_ids <- unique(pts0$track)
  logger.info(paste0("Input: ", nrow(data), " locations in ", length(track_ids), " tracks."))

  ## ---- track dropdown (only changes what is shown) ----
  output$track_ui <- renderUI({
    selectInput(ns("track_sel"), "Show track", choices = c(ALL_TRACKS, track_ids),
                selected = ALL_TRACKS, width = "400px")
  })
  shown_tracks <- reactive({
    sel <- input$track_sel
    if (is.null(sel) || sel == ALL_TRACKS || !sel %in% track_ids) track_ids else sel
  })

  ## ---- settings and Apply button ----
  current_settings <- reactive({
    list(
      gap_h            = to_hours(input$gap_value, input$gap_unit),
      ignore_scheduled = input$ignore_scheduled,
      min_seg_n        = input$min_seg_n
    )
  })
  # start value of the gap length from the data (used if no stored value)
  start_gap <- default_gap(tstats0)
  if (!is.null(start_gap)) {
    logger.info(paste0("Start value of the gap length from the data: ", start_gap$value, " ", start_gap$unit, "."))
  }
  # the settings are taken once when the App opens (so stored settings are used),
  # after that only when "Apply Changes" is clicked
  applied <- reactiveVal(NULL)
  observe({
    s <- current_settings()
    req(is.null(isolate(applied())), length(s) == 3,!any(vapply(s, is.null, logical(1))))
    if (is.na(s$gap_h) && !is.null(start_gap)) {
      # no stored gap length: fill in the value from the data
      updateNumericInput(session, "gap_value", value = start_gap$value)
      updateSelectInput(session, "gap_unit", selected = start_gap$unit)
      s$gap_h <- start_gap$value * UNIT_H[[start_gap$unit]]
    }
    applied(s)
  })
  observeEvent(input$apply, applied(current_settings()), ignoreInit = TRUE)
  settings <- reactive(req(applied()))
  pending <- reactive(!is.null(applied()) && !identical(current_settings(), applied()))

  problems <- reactive(check_settings(settings()))
  observeEvent(problems(), {
    if (length(problems()) > 0) logger.info(paste("Invalid settings:", paste(problems(), collapse = " ")))
  })
  output$apply_msg <- renderUI({
    note <- if (pending())
      div(style = "color: #0072B2; margin-top: 8px;",
          "Settings changed: click 'Apply Changes' to use them.")
    p <- problems()
    if (length(p) > 0) {
      return(tagList(note, div(style = "color: red; margin-top: 8px;", HTML(paste(p, collapse = "<br>")))))
    }
    if (!is_set(settings()$gap_h)) {
      return(tagList(note, div(style = "color: #b35c00; margin-top: 8px;",
                               "No gap length set: the tracks are not split by gap length.")))
    }
    # warning if the gap length is close to the resolution of some tracks
    n_close <- sum(res()$track_stats$close_to_res)
    warn <- if (n_close > 0)
      div(style = "color: #b35c00; margin-top: 8px;",
          sprintf("For %d track(s) the gap length is less than %d x the resolution, so normal sampling breaks may be split (see 'Check' in the Overview).",
                  n_close, WARN_RES_FACTOR))
    tagList(note, warn)
  })

  ## ---- gap detection (recalculated only when the settings change) ----
  res <- reactive({
    req(length(problems()) == 0)
    detect_gaps(pts0, tstats0, settings())
  })

  ## ---- data passed on to the next App ----
  result <- reactive({
    if (length(problems()) > 0) {
      logger.warn("Invalid settings: the input data are passed on without splitting.")
      return(data)
    }
    out <- apply_split(data, res()$pts)
    logger.info(paste0("Output: ", nrow(out), " locations in ",
                       length(unique(mt_track_id(out))), " segments."))
    out
  })

  ## ---- Gaps tab ----
  output$overview_table <- DT::renderDT({
    DT::datatable(short_overview(filter(res()$track_summary, track %in% shown_tracks())),
                  rownames = FALSE, selection = "none",
                  options = list(pageLength = 25, scrollX = TRUE))
  })

  gap_view <- reactive({
    filter(res()$gap_list, track %in% shown_tracks())
  })
  output$gap_table <- DT::renderDT({
    DT::datatable(format_table(select(gap_view(), -row), digits = 2),
                  rownames = FALSE,
                  # the first gap is selected by default, so its plot is shown right away
                  selection = list(mode = "single", selected = if (nrow(gap_view()) > 0) 1 else NULL),
                  options = list(pageLength = 10, scrollX = TRUE))
  })
  selected_gap <- reactive({
    i <- input$gap_table_rows_selected
    g <- gap_view()
    if (length(i) == 0 || i > nrow(g)) return(NULL)
    g[i, ]
  })
  output$gap_plot_ui <- renderUI({
    req(selected_gap())
    # keep the chosen window when another gap is selected (this UI is drawn again)
    win <- isolate(input$gap_window)
    if (is.null(win)) win <- GAP_WINDOW_H
    tagList(br(),
            selectInput(ns("gap_window"), "Show before and after the gap", width = "250px",
                        choices = GAP_WINDOW_CHOICES, selected = win),
            plotOutput(ns("gap_lags"), height = "350px"))
  })
  gap_window_h <- reactive({
    w <- suppressWarnings(as.numeric(input$gap_window))
    if (length(w) == 1 && !is.na(w)) w else GAP_WINDOW_H
  })
  output$gap_lags <- renderPlot({
    g <- selected_gap()
    req(g)
    plot_gap_lags(res(), g, gap_window_h())
  })

  ## ---- Plots tab ----
  curve_data <- reactive({
    threshold_curve(pts0, tstats0, shown_tracks(), settings())
  })
  # second curve: segments if scheduled gaps were split (only needed if they are not split)
  curve_alt <- reactive({
    s <- settings()
    if (!isTRUE(s$ignore_scheduled)) return(NULL)
    s$ignore_scheduled <- FALSE
    threshold_curve(pts0, tstats0, shown_tracks(), s)
  })
  # The drawn plot is kept for this session (bindCache): switching back to a plot type,
  # track or setting that was already shown reuses the image instead of drawing it again.
  output$gap_len_plot <- renderPlot({
    if (identical(input$plot_type, "curve")) {
      plot_threshold_curve(curve_data(), res(), shown_tracks(), settings(), curve_alt())
    } else {
      plot_lag_hist(res(), shown_tracks(), settings())
    }
  }) %>% bindCache(input$plot_type, shown_tracks(), settings(), cache = "session")
  output$timeline_plot <- renderPlot({
    plot_timeline(res(), shown_tracks(), settings())
  }, height = function() 210 + 40 * length(shown_tracks()))  # short for one track, grows with more
  # (no bindCache here: the timeline does not depend on the plot type, and replaying a
  #  cached plot with a height that depends on the data can fail when it is resized)

  ## ---- Downloads (always all tracks) ----
  write_csv_download <- function(df, file) {
    shinybusy::show_modal_spinner(spin = "fading-circle", text = "Preparing file ...")
    on.exit(shinybusy::remove_modal_spinner(), add = TRUE)
    utils::write.csv(format_table(df), file, row.names = FALSE)
  }
  output$dl_overview <- downloadHandler(
    filename = function() paste0("Split_Tracks_overview_", Sys.Date(), ".csv"),
    content  = function(file) write_csv_download(res()$track_summary, file)
  )
  output$dl_gaps <- downloadHandler(
    filename = function() paste0("Split_Tracks_gap_list_", Sys.Date(), ".csv"),
    content  = function(file) write_csv_download(select(res()$gap_list, -row), file)
  )

  # data must be returned. Either the unmodified input data, or the modified data by the app
  return(result)
}
