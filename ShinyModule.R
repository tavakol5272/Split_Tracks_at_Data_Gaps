## ShinyModule.R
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

# hours shown before and after a gap in the "Gap detail" tab
GAP_WINDOW_H <- 48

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

# Suggested threshold (seconds), a rule of thumb, not a published method:
# among the time lags at or above the track's median, look on a log scale for
# the widest empty stretch between consecutive values and take its middle.
suggest_threshold <- function(lag_s) {
  l <- lag_s[!is.na(lag_s) & lag_s > 0]
  if (length(l) < 3) return(NA_real_)
  v <- sort(unique(log10(l[l >= stats::median(l)])))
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
      n_locs       = n(),
      start        = min(time),
      end          = max(time),
      median_lag_s = if (any(lag_s > 0, na.rm = TRUE)) stats::median(lag_s[lag_s > 0], na.rm = TRUE) else NA_real_,
      suggested_s  = suggest_threshold(lag_s),
      .groups = "drop"
    )
}

# Scheduled gaps of one track: gaps with a similar start time of day (UTC) and
# a similar length, found on at least `min_prop` of the tracking days.
# Only the most common pattern of the track is detected.
find_scheduled <- function(time, lag_s, candidate, span_days, tol_min, min_prop) {
  out <- rep(FALSE, length(time))
  idx <- which(candidate)
  if (length(idx) < 2) return(out)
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
  if (n_days / max(span_days, 1) >= min_prop) out[idx[match]] <- TRUE
  out
}

# Check the settings; returns a vector of problems (empty if all is fine)
check_settings <- function(s) {
  bad <- function(x) !is.numeric(x) || length(x) != 1 || is.na(x)
  msg <- character(0)
  if (bad(s$k_median) || s$k_median <= 0) msg <- c(msg, "k must be a number larger than 0.")
  if (bad(s$min_gap_h) || s$min_gap_h < 0) msg <- c(msg, "The minimum gap (hours) must be 0 or larger.")
  if (bad(s$max_gap_d) || s$max_gap_d <= 0) msg <- c(msg, "The 'always split' gap (days) must be larger than 0.")
  if (bad(s$sched_tol_min) || s$sched_tol_min <= 0) msg <- c(msg, "The tolerance (minutes) must be larger than 0.")
  if (bad(s$sched_min_prop) || s$sched_min_prop < 0 || s$sched_min_prop > 1) msg <- c(msg, "The minimum share of days must be between 0 and 1.")
  if (bad(s$min_seg_n) || s$min_seg_n < 1) msg <- c(msg, "The minimum number of locations must be 1 or larger.")
  msg
}

# Find the gaps and segments for the given settings
detect_gaps <- function(pts, tstats, s) {
  tstats <- tstats %>%
    mutate(
      threshold_s = if (isTRUE(s$use_suggested)) coalesce(suggested_s, s$k_median * median_lag_s)
      else s$k_median * median_lag_s,
      threshold_s = pmax(threshold_s, s$min_gap_h * 3600, na.rm = TRUE)
    )
  
  pts <- pts %>%
    left_join(select(tstats, track, threshold_s), by = "track") %>%
    mutate(
      long   = !is.na(lag_s) & lag_s > threshold_s,
      always = !is.na(lag_s) & lag_s >= s$max_gap_d * 86400
    ) %>%
    group_by(track) %>%
    mutate(scheduled = find_scheduled(time, lag_s, long & !always,
                                      as.numeric(difftime(max(time), min(time), units = "days")),
                                      s$sched_tol_min, s$sched_min_prop)) %>%
    ungroup() %>%
    mutate(
      split_after = always | (long & !(scheduled & isTRUE(s$ignore_scheduled))),
      gap_type = case_when(
        always                                  ~ "split (>= max gap)",
        long & scheduled & isTRUE(s$ignore_scheduled) ~ "scheduled (no split)",
        long & scheduled                        ~ "split (scheduled)",
        long                                    ~ "split",
        TRUE                                    ~ "regular"
      )
    ) %>%
    group_by(track) %>%
    mutate(
      new_seg      = lag(split_after, default = FALSE),
      segment_nr   = 1L + cumsum(new_seg),
      gap_before_h = ifelse(new_seg, lag(lag_s) / 3600, NA_real_)
    ) %>%
    group_by(track, segment_nr) %>%
    mutate(segment_n_locs = n()) %>%
    ungroup() %>%
    mutate(
      segment_small    = segment_n_locs < s$min_seg_n,
      segment_track_id = paste0(track, "_seg", segment_nr)
    )
  
  gap_list <- pts %>%
    filter(gap_type != "regular") %>%
    transmute(gap_id = row_number(), row, track,
              gap_start = time, gap_end = time + lag_s,
              duration_h = lag_s / 3600, distance_m = dist_m, gap_type)
  
  segment_table <- pts %>%
    group_by(segment_track_id, original_track_id = track, segment_nr) %>%
    summarise(start = min(time), end = max(time), n_locs = n(),
              small = first(segment_small), gap_before_h = first(gap_before_h),
              .groups = "drop") %>%
    arrange(match(original_track_id, unique(pts$track)), segment_nr)
  
  gap_counts <- gap_list %>%
    group_by(track) %>%
    summarise(n_gaps         = n(),
              n_split        = sum(gap_type != "scheduled (no split)"),
              n_scheduled    = sum(gap_type %in% c("scheduled (no split)", "split (scheduled)")),
              shortest_gap_h = min(duration_h),
              longest_gap_h  = max(duration_h),
              .groups = "drop")
  
  seg_counts <- segment_table %>%
    group_by(track = original_track_id) %>%
    summarise(n_segments = n(), n_small = sum(small), .groups = "drop")
  
  track_summary <- tstats %>%
    mutate(median_lag_h = median_lag_s / 3600,
           suggested_h  = suggested_s / 3600,
           threshold_h  = threshold_s / 3600) %>%
    left_join(gap_counts, by = "track") %>%
    left_join(seg_counts, by = "track") %>%
    mutate(across(c(n_gaps, n_split, n_scheduled), ~ coalesce(.x, 0L))) %>%
    select(track, n_locs, start, end, median_lag_h, suggested_h, threshold_h,
           n_gaps, n_split, n_scheduled, shortest_gap_h, longest_gap_h,
           n_segments, n_small)
  
  list(pts = pts, track_stats = tstats, track_summary = track_summary,
       gap_list = gap_list, segment_table = segment_table)
}

# Build the output move2 object: new track ids, added columns, original track
# attributes copied to every segment. Rows are only removed if drop_small = TRUE.
apply_split <- function(data, pts, drop_small) {
  added <- c("original_track_id", "segment_nr", "segment_n_locs", "segment_small", "gap_before_h")
  clash <- intersect(added, names(data))
  if (length(clash) > 0) {
    logger.warn(paste0("Columns already present in the input data are overwritten: ",
                       paste(clash, collapse = ", ")))
  }
  out <- data
  out$original_track_id <- pts$track
  out$segment_nr        <- pts$segment_nr
  out$segment_n_locs    <- pts$segment_n_locs
  out$segment_small     <- pts$segment_small
  out$gap_before_h      <- pts$gap_before_h
  
  if (isTRUE(drop_small)) {
    if (all(pts$segment_small)) {
      logger.warn("All segments are smaller than the minimum size; no segment was removed.")
    } else if (any(pts$segment_small)) {
      logger.info(paste0("Removing ", sum(pts$segment_small), " locations in ",
                         length(unique(pts$segment_track_id[pts$segment_small])), " small segments."))
      out <- out[!pts$segment_small, ]
      pts <- pts[!pts$segment_small, ]
    }
  }
  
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
  out
}

# Format POSIXct columns in UTC and round numbers, for tables and CSV files
format_table <- function(df, digits = NULL) {
  for (i in names(df)) {
    if (inherits(df[[i]], "POSIXct")) df[[i]] <- format(df[[i]], "%Y-%m-%d %H:%M:%S", tz = "UTC")
    if (!is.null(digits) && is.double(df[[i]])) df[[i]] <- round(df[[i]], digits)
  }
  as.data.frame(df)
}

gap_colours <- c("regular" = "grey70", "split" = "#D55E00", "split (>= max gap)" = "#8B0000",
                 "split (scheduled)" = "#E69F00", "scheduled (no split)" = "#0072B2")

# Histogram of the time lags of one track (log scale)
plot_lag_hist <- function(res, tr, max_gap_d) {
  d <- filter(res$pts, track == tr, !is.na(lag_s), lag_s > 0)
  s <- filter(res$track_stats, track == tr)
  if (nrow(d) == 0) {
    return(ggplot() + annotate("text", x = 0, y = 0, label = "No time lags for this track.") + theme_void())
  }
  p <- ggplot(d, aes(lag_s / 3600, fill = gap_type)) +
    geom_histogram(bins = 60) +
    scale_x_log10() +
    scale_fill_manual(values = gap_colours) +
    geom_vline(xintercept = s$threshold_s / 3600, colour = "red") +
    geom_vline(xintercept = max_gap_d * 24, linetype = "dotted") +
    labs(x = "Time to next location (hours, log scale)", y = "Count", fill = "Gap type",
         title = tr,
         subtitle = "red line = threshold used, dashed = suggested threshold, dotted = 'always split' gap") +
    theme_bw()
  if (!is.na(s$suggested_s)) p <- p + geom_vline(xintercept = s$suggested_s / 3600, linetype = "dashed")
  p
}

# Timeline of the segments of the selected tracks
plot_timeline <- function(res, tracks) {
  seg <- filter(res$segment_table, original_track_id %in% tracks) %>%
    mutate(original_track_id = factor(original_track_id, levels = rev(tracks)))
  sch <- filter(res$gap_list, track %in% tracks,
                gap_type %in% c("scheduled (no split)", "split (scheduled)")) %>%
    mutate(track = factor(track, levels = rev(tracks)))
  ggplot(seg) +
    geom_segment(aes(x = start, xend = end, y = original_track_id, yend = original_track_id,
                     colour = factor(segment_nr %% 2)), linewidth = 4) +
    geom_point(aes(x = start, y = original_track_id, colour = factor(segment_nr %% 2)), size = 2) +
    geom_point(data = sch, aes(x = gap_start, y = track), shape = "|", size = 4, colour = "grey30") +
    scale_colour_manual(values = c("0" = "#0072B2", "1" = "#56B4E9"), guide = "none") +
    labs(x = "Time (UTC)", y = NULL,
         title = "Segments (alternating colours); dark ticks = scheduled gaps") +
    theme_bw()
}

# Map of the locations around one gap, with a dashed line across the gap
plot_gap_map <- function(data, res, g, window_h = GAP_WINDOW_H) {
  pts <- res$pts
  sel <- pts$track == g$track &
    pts$time >= g$gap_start - window_h * 3600 & pts$time <= g$gap_end + window_h * 3600
  sub <- data[sel, ]
  sub$when <- ifelse(mt_time(sub) <= g$gap_start, "before gap", "after gap")
  sub <- sub[!sf::st_is_empty(sub), ]
  if (nrow(sub) == 0) {
    return(ggplot() + annotate("text", x = 0, y = 0, label = "No coordinates around this gap.") + theme_void())
  }
  xy <- cbind(as.data.frame(sf::st_coordinates(sub)), when = sub$when)
  p <- ggplot() +
    geom_path(data = xy, aes(X, Y, colour = when)) +
    geom_sf(data = sub, aes(colour = when), size = 1.5) +
    scale_colour_manual(values = c("before gap" = "#0072B2", "after gap" = "#D55E00")) +
    labs(colour = NULL, x = NULL, y = NULL,
         title = sprintf("%s: gap of %.1f h, %s apart", g$track, g$duration_h,
                         ifelse(is.na(g$distance_m), "unknown distance", sprintf("%.0f m", g$distance_m))),
         subtitle = sprintf("Locations %d h before and after the gap", window_h)) +
    theme_bw()
  ends <- data[c(g$row, g$row + 1), ]
  if (!any(sf::st_is_empty(ends))) {
    e <- sf::st_coordinates(ends)
    p <- p + annotate("segment", x = e[1, 1], y = e[1, 2], xend = e[2, 1], yend = e[2, 2],
                      linetype = "dashed")
  }
  p
}

# Time lags around one gap
plot_gap_lags <- function(res, g, window_h = GAP_WINDOW_H) {
  d <- filter(res$pts, track == g$track, !is.na(lag_s), lag_s > 0,
              time >= g$gap_start - window_h * 3600, time <= g$gap_end + window_h * 3600)
  ggplot(d, aes(time, lag_s / 3600)) +
    annotate("rect", xmin = g$gap_start, xmax = g$gap_end,
             ymin = min(d$lag_s) / 3600 / 2, ymax = max(d$lag_s) / 3600 * 2,
             alpha = 0.15, fill = "red") +
    geom_line(colour = "grey50") +
    geom_point(aes(colour = gap_type)) +
    scale_colour_manual(values = gap_colours) +
    scale_y_log10() +
    labs(x = "Time (UTC)", y = "Time to next location (hours, log scale)", colour = "Gap type",
         title = "Time lags around the gap (shaded)") +
    theme_bw()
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
        h4("Tracks"),
        helpText("Selected tracks are shown; all tracks are always processed and passed on."),
        uiOutput(ns("track_ui")),
        fluidRow(
          column(6, actionButton(ns("select_all"), "Select All", class = "btn-sm")),
          column(6, actionButton(ns("unselect_all"), "Unselect All", class = "btn-sm"))
        ),
        hr(),
        h4("Gap threshold"),
        numericInput(ns("k_median"), "Gap if the time lag is longer than k x the track's median time lag (k)",
                     value = 10, min = 0, step = 1),
        numericInput(ns("min_gap_h"), "... and longer than (hours)", value = 3, min = 0, step = 0.5),
        numericInput(ns("max_gap_d"), "Always split at gaps of at least (days)", value = 30, min = 0, step = 1),
        checkboxInput(ns("use_suggested"), "Use the suggested threshold of each track instead of k (rule of thumb)",
                      value = FALSE),
        hr(),
        h4("Scheduled gaps"),
        checkboxInput(ns("ignore_scheduled"), "Do not split at scheduled (regular, e.g. night-time) gaps",
                      value = TRUE),
        numericInput(ns("sched_tol_min"), "Tolerance for start time and length (minutes)",
                     value = 60, min = 1, step = 5),
        numericInput(ns("sched_min_prop"), "Minimum share of tracking days with this gap (0-1)",
                     value = 0.5, min = 0, max = 1, step = 0.05),
        hr(),
        h4("Small segments"),
        numericInput(ns("min_seg_n"), "Flag segments with fewer locations than",
                     value = 5, min = 1, step = 1),
        checkboxInput(ns("drop_small"), "Remove flagged small segments from the output data", value = FALSE),
        hr(),
        actionButton(ns("apply"), "Apply Changes", class = "btn-primary btn-block"),
        uiOutput(ns("apply_msg")),
        hr(),
        h4("Download"),
        downloadButton(ns("dl_overview"), "Overview table (CSV)", class = "btn-sm"), br(), br(),
        downloadButton(ns("dl_gaps"), "Gap list (CSV)", class = "btn-sm"), br(), br(),
        downloadButton(ns("dl_segments"), "Segment table (CSV)", class = "btn-sm"), br(), br(),
        downloadButton(ns("dl_plots"), "Plots (PDF)", class = "btn-sm")
      ),
      mainPanel(
        width = 9,
        tabsetPanel(
          id = ns("tabs"),
          tabPanel("Overview", br(),
                   shinycssloaders::withSpinner(DT::DTOutput(ns("overview_table")))),
          tabPanel("Time lags", br(),
                   uiOutput(ns("hist_track_ui")),
                   shinycssloaders::withSpinner(plotOutput(ns("hist_plot"), height = "70vh"))),
          tabPanel("Timeline", br(),
                   shinycssloaders::withSpinner(plotOutput(ns("timeline_plot"), height = "auto"),
                                                proxy.height = "400px")),
          tabPanel("Gap list", br(),
                   helpText("Click a row to show this gap in the 'Gap detail' tab."),
                   shinycssloaders::withSpinner(DT::DTOutput(ns("gap_table")))),
          tabPanel("Gap detail", br(),
                   uiOutput(ns("gap_info")),
                   fluidRow(
                     column(6, plotOutput(ns("gap_map"), height = "65vh")),
                     column(6, plotOutput(ns("gap_lags"), height = "65vh"))
                   ))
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
  
  ## ---- track selection ----
  output$track_ui <- renderUI({
    checkboxGroupInput(ns("tracks"), NULL, choices = track_ids, selected = track_ids)
  })
  observeEvent(input$select_all, {
    updateCheckboxGroupInput(session, "tracks", selected = track_ids)
  }, ignoreInit = TRUE)
  observeEvent(input$unselect_all, {
    updateCheckboxGroupInput(session, "tracks", selected = character(0))
  }, ignoreInit = TRUE)
  
  # becomes TRUE once the track checkboxes exist (avoids a message at start-up)
  tracks_ready <- reactiveVal(FALSE)
  observeEvent(input$tracks, tracks_ready(TRUE), ignoreNULL = TRUE, once = TRUE)
  
  ## ---- settings and Apply button ----
  current_settings <- reactive({
    list(
      tracks           = input$tracks,
      k_median         = input$k_median,
      min_gap_h        = input$min_gap_h,
      max_gap_d        = input$max_gap_d,
      use_suggested    = input$use_suggested,
      ignore_scheduled = input$ignore_scheduled,
      sched_tol_min    = input$sched_tol_min,
      sched_min_prop   = input$sched_min_prop,
      min_seg_n        = input$min_seg_n,
      drop_small       = input$drop_small
    )
  })
  # until Apply is clicked for the first time, results follow the inputs
  # (so stored settings are shown when the App opens); after that only on Apply
  applied <- reactiveVal(NULL)
  observeEvent(input$apply, applied(current_settings()), ignoreInit = TRUE)
  settings <- reactive({
    if (is.null(applied())) current_settings() else applied()
  })
  
  problems <- reactive({
    s <- settings()
    p <- check_settings(s)
    if (tracks_ready() && length(s$tracks) == 0) p <- c(p, "Please select at least one track.")
    p
  })
  observeEvent(problems(), {
    if (length(problems()) > 0) logger.info(paste("Invalid selection:", paste(problems(), collapse = " ")))
  })
  output$apply_msg <- renderUI({
    p <- problems()
    if (length(p) == 0) return(NULL)
    div(style = "color: red; margin-top: 8px;", HTML(paste(p, collapse = "<br>")))
  })
  
  # tracks shown in plots and tables
  shown_tracks <- reactive({
    tr <- settings()$tracks
    req(length(tr) > 0)
    track_ids[track_ids %in% tr]
  })
  
  ## ---- gap detection (recalculated only when the settings change) ----
  res <- reactive({
    s <- settings()
    req(length(check_settings(s)) == 0)
    detect_gaps(pts0, tstats0, s)
  })
  
  ## ---- data passed on to the next App ----
  result <- reactive({
    s <- settings()
    if (length(check_settings(s)) > 0) {
      logger.warn("Invalid settings: the input data are passed on without splitting.")
      return(data)
    }
    out <- apply_split(data, res()$pts, s$drop_small)
    logger.info(paste0("Output: ", nrow(out), " locations in ",
                       length(unique(mt_track_id(out))), " segments."))
    out
  })
  
  ## ---- Overview tab ----
  output$overview_table <- DT::renderDT({
    tab <- filter(res()$track_summary, track %in% shown_tracks())
    DT::datatable(format_table(tab, digits = 2), rownames = FALSE, selection = "none",
                  options = list(pageLength = 25, scrollX = TRUE))
  })
  
  ## ---- Time lags tab ----
  output$hist_track_ui <- renderUI({
    ch  <- shown_tracks()
    sel <- isolate(input$hist_track)
    if (is.null(sel) || !sel %in% ch) sel <- ch[1]
    selectInput(ns("hist_track"), "Track", choices = ch, selected = sel)
  })
  output$hist_plot <- renderPlot({
    req(input$hist_track, input$hist_track %in% shown_tracks())
    plot_lag_hist(res(), input$hist_track, settings()$max_gap_d)
  })
  
  ## ---- Timeline tab ----
  output$timeline_plot <- renderPlot({
    plot_timeline(res(), shown_tracks())
  }, height = function() max(300, 30 * length(shown_tracks()) + 120))
  
  ## ---- Gap list tab ----
  gap_view <- reactive({
    filter(res()$gap_list, track %in% shown_tracks())
  })
  output$gap_table <- DT::renderDT({
    DT::datatable(format_table(select(gap_view(), -row), digits = 2),
                  rownames = FALSE, selection = "single",
                  options = list(pageLength = 15, scrollX = TRUE))
  })
  selected_gap <- reactive({
    i <- input$gap_table_rows_selected
    g <- gap_view()
    if (length(i) == 0 || i > nrow(g)) return(NULL)
    g[i, ]
  })
  observeEvent(input$gap_table_rows_selected, {
    updateTabsetPanel(session, "tabs", selected = "Gap detail")
  }, ignoreInit = TRUE)
  
  ## ---- Gap detail tab ----
  output$gap_info <- renderUI({
    if (is.null(selected_gap())) helpText("Click a gap in the 'Gap list' tab to show it here.")
  })
  output$gap_map <- renderPlot({
    g <- selected_gap()
    req(g)
    plot_gap_map(data, res(), g)
  })
  output$gap_lags <- renderPlot({
    g <- selected_gap()
    req(g)
    plot_gap_lags(res(), g)
  })
  
  ## ---- Downloads ----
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
  output$dl_segments <- downloadHandler(
    filename = function() paste0("Split_Tracks_segments_", Sys.Date(), ".csv"),
    content  = function(file) write_csv_download(res()$segment_table, file)
  )
  output$dl_plots <- downloadHandler(
    filename = function() paste0("Split_Tracks_plots_", Sys.Date(), ".pdf"),
    content  = function(file) {
      shinybusy::show_modal_spinner(spin = "fading-circle", text = "Preparing PDF ...")
      on.exit(shinybusy::remove_modal_spinner(), add = TRUE)
      tr <- shown_tracks()
      # first page: timeline of the selected tracks; then one histogram per track
      grDevices::pdf(file, width = 11, height = max(7, 0.3 * length(tr) + 2))
      on.exit(grDevices::dev.off(), add = TRUE)
      print(plot_timeline(res(), tr))
      for (t in tr) print(plot_lag_hist(res(), t, settings()$max_gap_d))
    }
  )
  
  # data must be returned. Either the unmodified input data, or the modified data by the app
  return(result)
    }