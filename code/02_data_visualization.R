library(data.table)
library(ggplot2)

# Configuration: run from the RStudio project root.
input_dir <- "data_processed"
figure_dir <- "figures"
result_dir <- "result"
run_mode <- "redraw" # "redraw": existing summary; "full": aggregate monthly CSVs
heatmap_top_n <- 9L
heatmap_zone_ids <- NULL # e.g. c(161L, 162L, 237L); NULL selects top zones
heatmap_extra_zone_ids <- 79L
od_top_n <- 15L
zone_levels <- 1:263
fare_levels <- c("flex_fare", "non_flex_fare", "unknown")
week_labels <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")

wd <- function(x) factor(x, levels = 1:7, labels = week_labels)

base_theme <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        plot.title = element_text(face = "bold"), legend.position = "bottom")
blue <- "#356CA5"
save_plot <- function(id, p, width = 10, height = 6, extra_theme = theme()) {
  ggsave(file.path(figure_dir, paste0(id, ".png")), p + base_theme + extra_theme,
         width = width, height = height, units = "in", dpi = 300, bg = "white")
  message("Saved: ", id)
}
fmt <- function(x) format(round(x, 2), big.mark = ",", scientific = FALSE, trim = TRUE)
hour_scale <- scale_x_continuous(breaks = seq(0, 23, 3), limits = c(-.5, 23.5))

# Shared plotting code: both modes use the same aggregate statistics.
summary_path <- file.path(result_dir, "02_DataVisualization_summary.csv")
lookup_path <- file.path("data_raw", "taxi_zone_lookup.csv")
lookup_url <- "https://d37ci6vzurychx.cloudfront.net/misc/taxi_zone_lookup.csv"
dir.create(figure_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(result_dir, showWarnings = FALSE, recursive = TRUE)

load_zones <- function() {
  if (!file.exists(lookup_path)) {
    dir.create(dirname(lookup_path), showWarnings = FALSE, recursive = TRUE)
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    status <- tryCatch(download.file(lookup_url, tmp, mode = "wb", quiet = TRUE),
                       error = function(e) 1L)
    if (status != 0L || !file.exists(tmp) || !file.copy(tmp, lookup_path)) {
      stop("Download the TLC Taxi Zone Lookup Table to ", lookup_path)
    }
  }
  z <- fread(lookup_path, select = c("LocationID", "Zone"))
  if (anyDuplicated(z$LocationID) || !all(zone_levels %in% z$LocationID) ||
      anyNA(z[LocationID %in% zone_levels, Zone])) stop("Invalid Taxi Zone lookup table.")
  setNames(z$Zone, as.character(z$LocationID))
}

compact_labels <- scales::label_number(scale_cut = scales::cut_short_scale())
wide_bar <- function() guide_colourbar(barwidth = grid::unit(10, "cm"),
                                       barheight = grid::unit(.45, "cm"))
heat <- scale_fill_gradient(low = "#EFF5FA", high = "#164B83",
                            labels = compact_labels, guide = wide_bar())
fare_colors <- c(flex_fare = "#D97736", non_flex_fare = "#356CA5", unknown = "#8A8F98")
fare_labels <- c(flex_fare = "Flex Fare", non_flex_fare = "Non-Flex Fare", unknown = "Unknown")

render_updates <- function(output) {
  message("Drawing from aggregate visualization summary...")
  zones <- load_zones()
  zone_name <- function(ids) unname(zones[as.character(ids)])
  zone_label <- function(ids) paste0(ids, " - ", zone_name(ids))
  wrap_label <- function(x, width = 22) vapply(x, function(y)
    paste(strwrap(y, width = width), collapse = "\n"), character(1), USE.NAMES = FALSE)
  # Extract existing numeric plot data; never read monthly trip files here.
  get_metric <- function(id, metric_name, keys, value_name = metric_name) {
    ans <- output[figure == id & metric == metric_name, c(keys, "value"), with = FALSE]
    if (!nrow(ans)) stop("Missing aggregate: ", id, " / ", metric_name)
    setnames(ans, "value", value_name)
    ans
  }
  update_note <- function(id, note_text) {
    output[figure == id & metric == "interpretation", detail := note_text]
  }

  id <- "04_weekday_hour_heatmap"
  d <- get_metric(id, "mean", c("weekday", "hour"))
  p <- ggplot(d, aes(hour, wd(weekday), fill = mean)) + geom_tile() + heat + hour_scale +
    scale_y_discrete(limits = rev(week_labels)) +
    labs(title = "Citywide weekly demand pattern", x = "Pickup hour", y = NULL, fill = "Mean trips")
  save_plot(id, p)

  id <- "05_top20_pickup_zones"
  rank <- get_metric(id, "trip_count", "pulocationid")
  setorder(rank, -trip_count, pulocationid)
  top <- head(rank, 20)
  top[, zone := factor(zone_label(pulocationid), levels = rev(zone_label(pulocationid)))]
  p <- ggplot(top, aes(zone, trip_count)) + geom_col(fill = blue) + coord_flip() +
    scale_y_continuous(labels = compact_labels) +
    labs(title = "Top 20 pickup zones", x = "Taxi zone (ID and name)", y = "Cleaned trips")
  save_plot(id, p, 12, 9)
  update_note(id, paste("Top pickup zone:", zone_label(rank$pulocationid[1]), "with",
                        fmt(100 * rank$trip_count[1] / sum(rank$trip_count)), "% of trips."))

  id <- "06_zone_weekday_hour_heatmap"
  selected <- if (is.null(heatmap_zone_ids)) head(rank$pulocationid, heatmap_top_n) else heatmap_zone_ids
  selected <- unique(c(selected, heatmap_extra_zone_ids))
  if (!length(selected) || any(!selected %in% zone_levels)) stop("Invalid heatmap zone selection.")
  d <- get_metric(id, "mean", c("pulocationid", "weekday", "hour"))
  d <- d[pulocationid %in% selected]
  d[, zone := factor(pulocationid, levels = selected, labels = wrap_label(zone_label(selected), 32))]
  p <- ggplot(d, aes(hour, wd(weekday), fill = mean)) + geom_tile() + heat + hour_scale +
    scale_y_discrete(limits = rev(week_labels)) + facet_wrap(~zone, ncol = 3) +
    labs(title = "Weekly pickup demand by zone", subtitle = "Selected pickup zones; common color scale",
         x = "Pickup hour", y = NULL, fill = "Mean trips")
  save_plot(id, p, 15, max(7, 3 * ceiling(length(selected) / 3) + 1))
  update_note(id, paste("Heatmap shows", length(selected), "selected zones (IDs:",
                        paste(selected, collapse = ", "), "). CSV covers all 263 zones with mean, median, SD, P25, P75, P95 and maximum."))

  id <- "07_origin_destination_matrix"
  od <- get_metric(id, "trip_count", c("pulocationid", "dolocationid"))
  origins <- head(od[, .(n = sum(trip_count)), by = pulocationid][order(-n, pulocationid), pulocationid], od_top_n)
  destinations <- head(od[, .(n = sum(trip_count)), by = dolocationid][order(-n, dolocationid), dolocationid], od_top_n)
  d <- od[pulocationid %in% origins & dolocationid %in% destinations]
  p <- ggplot(d, aes(factor(dolocationid, levels = destinations),
                     factor(pulocationid, levels = rev(origins)), fill = trip_count)) +
    geom_tile() + heat +
    scale_x_discrete(labels = function(x) wrap_label(zone_label(x), 20)) +
    scale_y_discrete(labels = function(x) wrap_label(zone_label(x), 28)) +
    labs(title = "Origin-destination trip matrix", subtitle = "Top origins and destinations among valid OD pairs",
         x = "Drop-off zone", y = "Pickup zone", fill = "Trips")
  save_plot(id, p, 17, 11, theme(axis.text.x = element_text(angle = 55, hjust = 1, size = 9),
                                 axis.text.y = element_text(size = 9)))

  id <- "11_distance_duration_relationship"
  d <- get_metric(id, "trip_count", c("distance_bin", "duration_bin"))
  p <- ggplot(d, aes(distance_bin + .5, duration_bin + 2.5, fill = trip_count)) +
    geom_tile(width = 1, height = 5) +
    scale_fill_viridis_c(trans = "log10", labels = compact_labels, guide = wide_bar()) +
    labs(title = "Trip distance vs duration", subtitle = "1-mile x 5-minute bins; log color scale",
         x = "Distance (miles; 0-30)", y = "Duration (minutes; 0-120)", fill = "Trips")
  save_plot(id, p)

  id <- "12_monthly_retention"
  d <- dcast(output[figure == id & metric %in% c("raw_rows", "clean_rows", "retention_pct")],
             month ~ metric, value.var = "value")
  d[, month_date := as.IDate(paste0(month, "-01"))]
  overall <- 100 * sum(d$clean_rows) / sum(d$raw_rows)
  lower <- min(90, floor(min(d$retention_pct) / 5) * 5)
  p <- ggplot(d, aes(month_date, retention_pct)) +
    geom_hline(yintercept = overall, color = fare_colors[["flex_fare"]], linetype = "dashed", linewidth = .8) +
    geom_line(color = blue) + geom_point(color = blue, size = 1.4) +
    scale_x_date(date_breaks = "6 months", date_labels = "%Y-%m") +
    scale_y_continuous(breaks = seq(lower, 100, if (lower >= 90) 2 else 5)) +
    coord_cartesian(ylim = c(lower, 100)) +
    labs(title = "Monthly cleaning retention rate",
         subtitle = paste0("Dashed line: weighted overall retention = ", sprintf("%.2f", overall), "%"),
         x = NULL, y = "Retention (%)", caption = paste0("Focused y-axis: ", lower, "-100%."))
  save_plot(id, p)

  id <- "14_monthly_fare_type_composition"
  totals <- get_metric(id, "trip_count", c("month", "fare_type"))
  active <- totals[, .(n = sum(trip_count)), by = fare_type][n > 0, fare_type]
  active <- fare_levels[fare_levels %in% active]
  if (!length(active)) stop("No active fare types in summary.")
  fare_factor <- function(x) factor(x, levels = active)
  fill_scale <- scale_fill_manual(values = fare_colors, breaks = active, labels = unname(fare_labels[active]))
  color_scale <- scale_color_manual(values = fare_colors, breaks = active, labels = unname(fare_labels[active]))
  d <- get_metric(id, "share_pct", c("month", "fare_type"))[fare_type %in% active]
  p <- ggplot(d, aes(as.IDate(paste0(month, "-01")), share_pct, fill = fare_factor(fare_type))) +
    geom_col(width = 25) + scale_x_date(date_breaks = "6 months", date_labels = "%Y-%m") + fill_scale +
    labs(title = "Monthly fare-type composition", x = NULL, y = "Share of cleaned trips (%)", fill = "Fare type")
  save_plot(id, p, 12, 6)

  id <- "15_fare_distribution_by_type"
  d <- get_metric(id, "share_pct", c("fare_type", "bin_kind", "bin_start"))[
    fare_type %in% active & bin_kind == "in_range"]
  p <- ggplot(d, aes(bin_start + 2.5, share_pct, color = fare_factor(fare_type))) +
    geom_line(linewidth = 1) + geom_point(size = 1) + color_scale +
    labs(title = "Total amount distribution by fare type", subtitle = "5-dollar bins; denominator includes all trips of each type",
         x = "Total amount (USD; 0-100)", y = "Share of trips within fare type (%)", color = "Fare type")
  save_plot(id, p)

  id <- "16_hourly_demand_by_fare_type"
  d <- get_metric(id, "mean", c("fare_type", "hour"))[fare_type %in% active]
  p <- ggplot(d, aes(hour, mean, color = fare_factor(fare_type))) + geom_line(linewidth = 1) +
    color_scale + hour_scale + scale_y_continuous(labels = scales::label_comma()) +
    labs(title = "Average hourly demand by fare type", x = "Pickup hour", y = "Mean trips per observed hour", color = "Fare type")
  save_plot(id, p)
  peak <- d[, .SD[which.max(mean)], by = fare_type]
  update_note(id, paste(paste0(fare_labels[peak$fare_type], " peak: ", peak$hour, ":00 (", fmt(peak$mean), " trips)"), collapse = "; "))

  # Keep all existing metric rows, including zero-count fare types, for reproducibility.
  output[, `:=`(pickup_zone_name = zone_name(pulocationid),
                dropoff_zone_name = zone_name(dolocationid))]
  output
}

if (run_mode == "redraw") {
  if (!file.exists(summary_path)) stop("Visualization summary not found. Set run_mode to full.")
  output <- fread(summary_path, na.strings = "NA")
  output <- render_updates(output)
  fwrite(output, summary_path, na = "NA")
  message("Redraw finished. Existing aggregate values retained; no monthly trip files read. Summary: ", summary_path)
} else if (run_mode == "full") {
  files <- sort(list.files(input_dir, "^yellow_tripdata_[0-9]{4}-[0-9]{2}\\.csv$",
                           full.names = TRUE))
  if (!length(files)) stop("No cleaned monthly CSV files found.")
  months <- sub("^yellow_tripdata_(.*)\\.csv$", "\\1", basename(files))
  cleaning <- fread(file.path(result_dir, "01_DataClearning_Summary.csv"))
  monthly <- dcast(cleaning[section == "rows" & metric %in%
                             c("raw_rows", "clean_rows", "removed_rows", "retention_pct")],
                   month ~ metric, value.var = "value")
  if (!setequal(months, monthly$month)) stop("Monthly CSV files and cleaning summary do not match.")
  if (any(cleaning[section == "inventory" & metric == "file_present", value] != 1)) {
    warning("Some expected raw months are missing; missing months are not treated as zero demand.")
  }

  # Fixed display bins; underflow and overflow are included in the CSV summary.
  spec <- data.table(variable = c("trip_distance", "trip_duration_min", "fare_amount", "total_amount"),
                     low = c(0, 0, -20, 0), high = c(30, 120, 100, 100),
                     width = c(1, 5, 5, 5))

  hist_counts <- function(x, low, high, width) {
    nbin <- as.integer(round((high - low) / width))
    bin <- rep(NA_integer_, length(x))
    valid <- is.finite(x)
    bin[valid & x < low] <- -1L
    bin[valid & x >= high] <- nbin
    inside <- which(valid & x >= low & x < high)
    bin[inside] <- as.integer(floor((x[inside] - low) / width))
    data.table(bin = bin)[, .(trip_count = .N), by = bin]
  }

  moments <- function(x) {
    x <- x[is.finite(x)]
    data.table(n_valid = length(x), total = sum(x), squares = sum(x^2),
               minimum = if (length(x)) min(x) else NA_real_,
               maximum = if (length(x)) max(x) else NA_real_)
  }

  read_month <- function(file, month_id) {
    message("Aggregating: ", month_id)
    classes <- list(character = "tpep_pickup_datetime",
                    integer = c("pulocationid", "dolocationid", "payment_type"),
                    numeric = c("trip_distance", "trip_duration_min", "fare_amount", "total_amount"))
    dt <- fread(file, select = unlist(classes, use.names = FALSE),
                colClasses = classes, na.strings = c("NA", ""), showProgress = FALSE)
    if (nrow(dt) != monthly[month == month_id, clean_rows]) {
      stop("Row count differs from cleaning summary: ", month_id)
    }
    # Stage 1 exports NYC local clock strings, not UTC instants.
    dt[, `:=`(date = as.IDate(substr(tpep_pickup_datetime, 1L, 10L)),
              hour = as.integer(substr(tpep_pickup_datetime, 12L, 13L)),
              fare_type = fcase(payment_type == 0L, "flex_fare",
                                payment_type %in% 1:5, "non_flex_fare", default = "unknown"))]
    if (anyNA(dt$date) || anyNA(dt$hour) || any(!dt$hour %in% 0:23) ||
        any(!dt$pulocationid %in% zone_levels)) stop("Invalid cleaned pickup data: ", month_id)

    hourly <- dt[, .(trip_count = .N), by = .(date, hour, pulocationid)]
    type_hour <- dt[, .(trip_count = .N), by = .(date, hour, fare_type)]
    od <- dt[dolocationid %in% zone_levels,
             .(trip_count = .N), by = .(pulocationid, dolocationid)]

    hist <- rbindlist(lapply(seq_len(nrow(spec)), function(i) {
      s <- spec[i]
      h <- hist_counts(dt[[s$variable]], s$low, s$high, s$width)
      h[, variable := s$variable]
      h
    }))
    stats <- rbindlist(lapply(spec$variable, function(v) {
      out <- moments(dt[[v]])
      out[, `:=`(variable = v, n_missing = nrow(dt) - n_valid)]
      out
    }))
    type_hist <- dt[, hist_counts(total_amount, 0, 100, 5), by = fare_type]
    type_stats <- dt[, moments(total_amount), by = fare_type]

    # Exact 2D counts, not a scatterplot sample; the plot uses a focused range.
    relation <- dt[trip_distance >= 0 & trip_distance < 30 &
                     trip_duration_min >= 0 & trip_duration_min < 120,
                   .(trip_count = .N),
                   by = .(distance_bin = floor(trip_distance),
                          duration_bin = 5 * floor(trip_duration_min / 5))]
    list(hourly = hourly, type_hour = type_hour, od = od, hist = hist,
         stats = stats, type_hist = type_hist, type_stats = type_stats, relation = relation)
  }

  parts <- vector("list", length(files))
  for (i in seq_along(files)) {
    parts[[i]] <- read_month(files[i], months[i])
    gc(verbose = FALSE)
  }
  combine <- function(name) rbindlist(lapply(parts, `[[`, name))
  hourly <- combine("hourly")
  type_hour <- combine("type_hour")
  od <- combine("od")[, .(trip_count = sum(trip_count)), by = .(pulocationid, dolocationid)]
  hist <- combine("hist")[, .(trip_count = sum(trip_count)), by = .(variable, bin)]
  stats <- combine("stats")
  type_hist <- combine("type_hist")[, .(trip_count = sum(trip_count)), by = .(fare_type, bin)]
  type_stats <- combine("type_stats")
  relation <- combine("relation")[, .(trip_count = sum(trip_count)), by = .(distance_bin, duration_bin)]
  rm(parts)
  gc(verbose = FALSE)

  # Observed citywide clock hours define coverage. Zero-fill zones and fare types
  # only within these hours; a citywide missing hour is not assumed to be zero.
  city <- hourly[, .(trip_count = sum(trip_count)), by = .(date, hour)]
  if (!nrow(city)) stop("No cleaned trips available for visualization.")
  city[, `:=`(weekday = as.integer(format(date, "%u")), month = format(date, "%Y-%m"))]
  city[, period := fifelse(weekday <= 5L, "Weekday", "Weekend")]
  slots <- city[, .(date, hour, weekday, period)]
  count_stats <- function(x) {
    x <- as.numeric(x)
    q <- quantile(x, c(.25, .75, .95), names = FALSE)
    list(n_observations = length(x), total_trips = sum(x), mean = mean(x),
         median = median(x), sd = sd(x), p25 = q[1], p75 = q[2], p95 = q[3], max = max(x))
  }

  pool_stats <- function(n, total, squares, minimum, maximum) {
    N <- sum(n)
    if (!N) return(list(n_valid = 0, mean = NA_real_, sd = NA_real_, min = NA_real_, max = NA_real_))
    S <- sum(total)
    list(n_valid = N, mean = S / N,
         sd = if (N > 1) sqrt(max(0, (sum(squares) - S^2 / N) / (N - 1))) else NA_real_,
         min = min(minimum, na.rm = TRUE), max = max(maximum, na.rm = TRUE))
  }

  # Common figure style and a long-format summary with numeric data and text notes.
  summary_parts <- list()
  add <- function(id, x, metrics, detail = "") {
    x <- copy(x)
    x[, (metrics) := lapply(.SD, as.numeric), .SDcols = metrics]
    out <- melt(x, id.vars = setdiff(names(x), metrics), measure.vars = metrics,
                variable.name = "metric", value.name = "value", variable.factor = FALSE)
    out[, `:=`(figure = id, detail = detail)]
    summary_parts[[length(summary_parts) + 1L]] <<- out
  }
  note <- function(id, text) {
    summary_parts[[length(summary_parts) + 1L]] <<-
      data.table(figure = id, metric = "interpretation", value = NA_real_, detail = text)
  }
  count_metrics <- c("n_observations", "total_trips", "mean", "median", "sd", "p25", "p75", "p95", "max")

  # 01. Monthly demand
  id <- "01_monthly_demand"
  monthly_demand <- city[, .(trip_count = sum(trip_count), observed_hours = .N,
                             observed_days = uniqueN(date)), by = month][order(month)]
  monthly_demand[, `:=`(month_date = as.IDate(paste0(month, "-01")),
                         mean_daily_trips = trip_count / observed_days)]
  monthly_demand[, calendar_days := as.integer(as.IDate(format(month_date + 32L, "%Y-%m-01")) - month_date)]
  monthly_demand[, unobserved_clock_hours := 24L * calendar_days - observed_hours]
  p <- ggplot(monthly_demand, aes(month_date, trip_count)) + geom_line(color = blue) +
    geom_point(color = blue, size = 1.4) + scale_y_continuous(labels = scales::label_comma()) +
    scale_x_date(date_breaks = "6 months", date_labels = "%Y-%m") +
    labs(title = "Monthly Yellow Taxi demand", x = NULL, y = "Cleaned trips")
  save_plot(id, p)
  add(id, monthly_demand[, .(month, trip_count, observed_hours, observed_days, mean_daily_trips, calendar_days, unobserved_clock_hours)],
      c("trip_count", "observed_hours", "observed_days", "mean_daily_trips", "calendar_days", "unobserved_clock_hours"),
      "Nominal 24-hour local clock days; missing slots may include spring DST transition")
  note(id, paste("Highest monthly trip count:", monthly_demand[which.max(trip_count), month],
                 fmt(max(monthly_demand$trip_count)), "trips. Missing months are not zero."))

  # 02. Average daily demand by weekday
  id <- "02_weekday_demand"
  daily <- city[, .(trip_count = sum(trip_count)), by = .(date, weekday)]
  weekday <- daily[, count_stats(trip_count), by = weekday][order(weekday)]
  p <- ggplot(weekday, aes(wd(weekday), mean)) + geom_col(fill = blue) +
    scale_y_continuous(labels = scales::label_comma()) +
    labs(title = "Average daily demand by weekday", x = NULL, y = "Mean trips per observed day")
  save_plot(id, p)
  add(id, weekday, count_metrics)
  note(id, paste("Highest mean daily demand:", week_labels[weekday[which.max(mean), weekday]],
                 fmt(max(weekday$mean)), "trips. Uses observed days; partial-day coverage is not independently verified."))

  # 03. Hourly demand: weekday vs weekend
  id <- "03_hourly_weekday_weekend"
  period_hour <- city[, count_stats(trip_count), by = .(period, hour)]
  p <- ggplot(period_hour, aes(hour, mean, color = period)) + geom_line(linewidth = 1) +
    hour_scale + scale_y_continuous(labels = scales::label_comma()) +
    labs(title = "Hourly demand: weekdays vs weekends", x = "Pickup hour", y = "Mean trips per observed hour", color = NULL)
  save_plot(id, p)
  add(id, period_hour, count_metrics)
  peak <- period_hour[, .SD[which.max(mean)], by = period]
  note(id, paste(paste0(peak$period, " peak: ", peak$hour, ":00 (", fmt(peak$mean), " trips)"), collapse = "; "))

  # 04. Citywide weekday-hour heatmap
  id <- "04_weekday_hour_heatmap"
  city_week <- city[, count_stats(trip_count), by = .(weekday, hour)]
  add(id, city_week, count_metrics)
  peak <- city_week[which.max(mean)]
  note(id, paste("Peak weekly slot:", week_labels[peak$weekday], paste0(peak$hour, ":00;"), fmt(peak$mean), "mean trips."))

  # 05. Pickup-zone ranking (all zones in summary)
  id <- "05_top20_pickup_zones"
  zone_rank <- hourly[, .(trip_count = sum(trip_count)), by = pulocationid]
  zone_rank <- merge(data.table(pulocationid = zone_levels), zone_rank, by = "pulocationid", all.x = TRUE)
  zone_rank[is.na(trip_count), trip_count := 0]
  setorder(zone_rank, -trip_count, pulocationid)
  zone_rank[, `:=`(rank = seq_len(.N), share_pct = 100 * trip_count / sum(trip_count))]
  add(id, zone_rank, c("rank", "trip_count", "share_pct"))
  note(id, paste("Top pickup zone:", zone_rank$pulocationid[1], "with", fmt(zone_rank$share_pct[1]), "% of trips."))

  # 06. Zone-weekday-hour distribution (all 263 zones, including local zero counts)
  id <- "06_zone_weekday_hour_heatmap"
  setkey(hourly, pulocationid, date, hour)
  zone_week <- rbindlist(lapply(zone_levels, function(z) {
    x <- hourly[J(z), .(date, hour, trip_count), nomatch = 0L]
    x <- x[slots, on = .(date, hour)]
    x[is.na(trip_count), trip_count := 0]
    ans <- x[, count_stats(trip_count), by = .(weekday, hour)]
    ans[, pulocationid := z]
    ans
  }))
  add(id, zone_week, count_metrics, "Distribution across observed dates; zero-filled zone-hours included")
  note(id, "CSV covers all 263 zones with mean, median, SD, P25, P75, P95 and maximum.")

  # 07. Origin-destination matrix (full valid-zone pairs in summary)
  id <- "07_origin_destination_matrix"
  full_od <- od[CJ(pulocationid = zone_levels, dolocationid = zone_levels), on = .(pulocationid, dolocationid)]
  full_od[is.na(trip_count), trip_count := 0]
  add(id, full_od, "trip_count")
  excluded_od <- sum(city$trip_count) - sum(od$trip_count)
  add(id, data.table(excluded_dropoff = excluded_od), "excluded_dropoff")
  note(id, paste(fmt(excluded_od), "trips excluded from OD only because drop-off zone is missing or outside 1-263."))

  # 08-10. Trip characteristic histograms and exact descriptive statistics
  hist <- merge(hist, spec, by = "variable")
  hist[, bin_kind := fcase(is.na(bin), "missing", bin == -1L, "below_range",
                          bin >= round((high - low) / width), "above_range", default = "in_range")]
  hist[, `:=`(bin_start = fifelse(bin_kind == "in_range", low + bin * width,
                                   fifelse(bin_kind == "above_range", high, NA_real_)),
              bin_end = fifelse(bin_kind == "in_range", low + (bin + 1) * width,
                                 fifelse(bin_kind == "below_range", low, NA_real_)))]
  pooled <- stats[, c(pool_stats(n_valid, total, squares, minimum, maximum),
                      list(n_missing = sum(n_missing))), by = variable]
  plot_hist <- function(id, vars, title, x_label, height = 6) {
    h <- hist[variable %in% vars]
    inside <- h[bin_kind == "in_range"]
    # Each bar represents a fixed-width half-open bin [start, end).
    p <- ggplot(inside, aes(xmin = bin_start, xmax = bin_end, ymin = 0, ymax = trip_count)) +
      geom_rect(fill = blue, color = "white", linewidth = .15) +
      scale_y_continuous(labels = scales::label_comma()) +
      labs(title = title, subtitle = "Focused display range; all tails and missing values in summary", x = x_label, y = "Trips")
    if (length(vars) > 1L) p <- p + facet_wrap(~variable, scales = "free_x", ncol = 1)
    save_plot(id, p, height = height)
    add(id, h[, .(variable, bin_kind, bin_start, bin_end, trip_count)], "trip_count")
    ps <- pooled[variable %in% vars]
    add(id, ps, c("n_valid", "n_missing", "mean", "sd", "min", "max"), "All finite values, including tails")
    tail_counts <- h[bin_kind != "in_range", .(outside_or_missing = sum(trip_count)), by = variable]
    note(id, paste(paste0(ps$variable, ": mean = ", fmt(ps$mean), "; SD = ", fmt(ps$sd)), collapse = " | "))
    if (nrow(tail_counts)) note(id, paste(paste0(tail_counts$variable, ": ", fmt(tail_counts$outside_or_missing), " outside range or missing"), collapse = " | "))
  }
  plot_hist("08_trip_distance_distribution", "trip_distance", "Trip distance distribution", "Distance (miles)")
  plot_hist("09_trip_duration_distribution", "trip_duration_min", "Trip duration distribution", "Duration (minutes)")
  plot_hist("10_trip_fare_distribution", c("fare_amount", "total_amount"), "Trip fare and total amount distributions", "USD", 8)

  # 11. Distance-duration relationship using all in-range observations
  id <- "11_distance_duration_relationship"
  add(id, relation, "trip_count", "Bin starts; width 1 mile and 5 minutes")
  add(id, data.table(in_range = sum(relation$trip_count),
                     outside_or_missing = sum(city$trip_count) - sum(relation$trip_count)),
      c("in_range", "outside_or_missing"))
  note(id, paste("Exact counts of", fmt(sum(relation$trip_count)), "trips in the displayed range; no sampling."))

  # 12. Monthly data retention
  id <- "12_monthly_retention"
  add(id, monthly[, .(month, raw_rows, clean_rows, removed_rows, retention_pct)],
      c("raw_rows", "clean_rows", "removed_rows", "retention_pct"))
  note(id, paste("Weighted overall retention:", fmt(100 * sum(monthly$clean_rows) / sum(monthly$raw_rows)),
                 "%; lowest month:", monthly[which.min(retention_pct), month], paste0("(", fmt(min(monthly$retention_pct)), "%).")))

  # 13. Missingness in cleaned files; structural absence is not treated as zero.
  id <- "13_clean_missingness_heatmap"
  missing <- merge(cleaning[section == "missing" & metric == "clean_missing", .(month, field, missing_count = value)],
                   monthly[, .(month, clean_rows)], by = "month")
  missing[, missing_pct := fifelse(clean_rows > 0, 100 * missing_count / clean_rows, NA_real_)]
  p <- ggplot(missing, aes(as.IDate(paste0(month, "-01")), field, fill = missing_pct)) +
    geom_tile() + scale_x_date(date_breaks = "6 months", date_labels = "%Y-%m") +
    scale_fill_gradient(low = "#EFF5FA", high = "#164B83", limits = c(0, 100), na.value = "grey80") +
    labs(title = "Missing values after cleaning", subtitle = "Includes structural missingness", x = NULL, y = NULL, fill = "Missing (%)")
  save_plot(id, p, 13, 9)
  add(id, missing, c("missing_count", "clean_rows", "missing_pct"))
  miss_total <- missing[, .(missing_pct = 100 * sum(missing_count) / sum(clean_rows)), by = field]
  note(id, paste("Highest overall missing rate:", miss_total[which.max(missing_pct), field],
                 paste0(fmt(max(miss_total$missing_pct)), "%."), "NA is not interpreted as zero or necessarily as an error."))

  # 14. Monthly fare-type composition (payment_type 0 per latest TLC dictionary)
  id <- "14_monthly_fare_type_composition"
  type_month <- type_hour[, .(trip_count = sum(trip_count)), by = .(month = format(date, "%Y-%m"), fare_type)]
  type_month <- type_month[CJ(month = months, fare_type = fare_levels), on = .(month, fare_type)]
  type_month[is.na(trip_count), trip_count := 0]
  type_month[, share_pct := if (sum(trip_count) > 0) 100 * trip_count / sum(trip_count) else NA_real_, by = month]
  add(id, type_month, c("trip_count", "share_pct"))
  note(id, paste("Flex Fare share:", fmt(type_month[month == min(months) & fare_type == "flex_fare", share_pct]),
                 "% in", min(months), "and", fmt(type_month[month == max(months) & fare_type == "flex_fare", share_pct]), "% in", max(months),
                 ". Historical payment code interpretation assumes the latest TLC dictionary applies."))

  # 15. Total amount distribution by fare type (share, not absolute counts)
  id <- "15_fare_distribution_by_type"
  type_hist[, share_pct := 100 * trip_count / sum(trip_count), by = fare_type]
  type_hist[, bin_kind := fcase(is.na(bin), "missing", bin == -1L, "below_range", bin >= 20L, "above_range", default = "in_range")]
  type_hist[, `:=`(bin_start = fifelse(bin_kind == "in_range", bin * 5, fifelse(bin_kind == "above_range", 100, NA_real_)),
                   bin_end = fifelse(bin_kind == "in_range", (bin + 1) * 5, fifelse(bin_kind == "below_range", 0, NA_real_)))]
  add(id, type_hist[, .(fare_type, bin_kind, bin_start, bin_end, trip_count, share_pct)], c("trip_count", "share_pct"))
  tp <- type_stats[, pool_stats(n_valid, total, squares, minimum, maximum), by = fare_type]
  add(id, tp, c("n_valid", "mean", "sd", "min", "max"), "All finite total amounts")
  note(id, paste(paste0(tp$fare_type, ": mean total amount $", fmt(tp$mean)), collapse = " | "))

  # 16. Hourly demand by fare type; use the same observed hour denominator.
  id <- "16_hourly_demand_by_fare_type"
  type_grid <- slots[rep(seq_len(.N), each = length(fare_levels))]
  type_grid[, fare_type := rep(fare_levels, times = nrow(slots))]
  type_complete <- type_hour[type_grid, on = .(date, hour, fare_type)]
  type_complete[is.na(trip_count), trip_count := 0]
  type_profile <- type_complete[, count_stats(trip_count), by = .(fare_type, hour)]
  add(id, type_profile, count_metrics)
  peak <- type_profile[, .SD[which.max(mean)], by = fare_type]
  note(id, paste(paste0(peak$fare_type, " peak: ", peak$hour, ":00 (", fmt(peak$mean), " trips)"), collapse = "; "))

  # Export all plot data and generated text interpretations.
  output <- rbindlist(summary_parts, fill = TRUE, use.names = TRUE)
  setcolorder(output, c("figure", "metric", "value", "detail"))
  output <- render_updates(output)
  fwrite(output, summary_path, na = "NA")
  message("Finished ", length(files), " month(s). Figures: ", figure_dir, "; Summary: ", summary_path)

} else {
  stop("run_mode must be redraw or full.")
}
