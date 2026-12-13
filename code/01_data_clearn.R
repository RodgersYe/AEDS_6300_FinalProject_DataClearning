library(arrow)
library(data.table)

# NULL processes all months; use "2022-01" for a single-month run.
test_month <- NULL

files <- sort(list.files("data_raw", "^yellow_tripdata_[0-9]{4}-[0-9]{2}\\.parquet$",
                         full.names = TRUE))
if (!length(files)) stop("No monthly Parquet files found in data_raw.")
months <- sub("^yellow_tripdata_(.*)\\.parquet$", "\\1", basename(files))
expected <- format(seq(as.Date("2022-01-01"),
                       as.Date(paste0(max(c(months, "2026-10")), "-01")),
                       by = "month"), "%Y-%m")
dir.create("data_processed", showWarnings = FALSE)
dir.create("result", showWarnings = FALSE)

# Canonical column names and R types, based on the TLC dictionary.
types <- c(vendorid = "integer", tpep_pickup_datetime = "datetime",
           tpep_dropoff_datetime = "datetime", passenger_count = "integer",
           trip_distance = "numeric", ratecodeid = "integer",
           store_and_fwd_flag = "character", pulocationid = "integer",
           dolocationid = "integer", payment_type = "integer",
           fare_amount = "numeric", extra = "numeric", mta_tax = "numeric",
           tip_amount = "numeric", tolls_amount = "numeric",
           improvement_surcharge = "numeric", total_amount = "numeric",
           congestion_surcharge = "numeric", airport_fee = "numeric",
           cbd_congestion_fee = "numeric", request_source = "character")
core_fee_fields <- c("fare_amount", "total_amount")
optional_fee_fields <- c("extra", "mta_tax", "tip_amount", "tolls_amount",
                         "improvement_surcharge", "congestion_surcharge",
                         "airport_fee", "cbd_congestion_fee")
required <- c("tpep_pickup_datetime", "tpep_dropoff_datetime", "pulocationid",
              core_fee_fields)

is_missing <- function(x) {
  is.na(x) | if (is.character(x)) trimws(x) == "" else FALSE
}

convert <- function(x, type) {
  if (type == "datetime") {
    # UTC is a carrier for NYC local clock values, not a timezone conversion.
    if (inherits(x, "POSIXt")) {
      tz <- attr(x, "tzone")
      if (length(tz) && !is.na(tz[1]) && nzchar(tz[1]) &&
          !tz[1] %in% c("UTC", "GMT")) {
        x <- format(x, "%Y-%m-%d %H:%M:%OS", tz = "America/New_York")
      } else {
        return(as.POSIXct(as.numeric(x), origin = "1970-01-01", tz = "UTC"))
      }
    }
    return(as.POSIXct(sub("T", " ", as.character(x), fixed = TRUE),
                      format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"))
  }
  if (type == "character") {
    x <- trimws(as.character(x))
    x[x == ""] <- NA_character_
    return(x)
  }
  x <- suppressWarnings(as.numeric(x))
  x[!is.finite(x)] <- NA_real_
  if (type == "integer") {
    x[x != trunc(x) | abs(x) > .Machine$integer.max] <- NA_real_
    return(as.integer(x))
  }
  x
}

report <- function(month, section, metric, value = NA_real_,
                   field = NA_character_, detail = NA_character_) {
  data.table(month, section, field, metric, value, detail)
}

clean_month <- function(file, month) {
  message("Processing: ", month)
  dt <- as.data.table(read_parquet(file))
  n_raw <- nrow(dt)
  original_names <- names(dt)
  setnames(dt, tolower(trimws(original_names)))
  if (anyDuplicated(names(dt))) stop("Conflicting column names: ", month)
  # A missing required column is a schema error, not a reason to erase a month.
  absent_required <- setdiff(required, names(dt))
  if (length(absent_required)) {
    stop("Missing required columns in ", month, ": ",
         paste(absent_required, collapse = ", "))
  }
  name_map <- setNames(original_names, names(dt))
  extra_cols <- setdiff(names(dt), names(types))
  duplicates <- duplicated(dt)

  # Audit input types and missingness, then normalize the schema.
  audit <- lapply(names(types), function(nm) {
    present <- nm %in% names(dt)
    x <- if (present) dt[[nm]] else rep(NA, n_raw)
    missing <- is_missing(x)
    raw_type <- if (present) paste(class(x), collapse = "/") else "ABSENT"
    y <- convert(x, types[[nm]])
    set(dt, j = nm, value = y)
    rbindlist(list(
      report(month, "schema", "raw_name", field = nm,
             detail = if (present) unname(name_map[nm]) else "ABSENT"),
      report(month, "schema", "raw_type", field = nm, detail = raw_type),
      report(month, "schema", "target_type", field = nm, detail = types[[nm]]),
      report(month, "missing", "raw_missing", if (present) sum(missing) else NA_real_,
             nm, if (present) NA_character_ else "column absent"),
      report(month, "quality", "conversion_to_na", sum(!missing & is.na(y)), nm)
    ))
  })
  if (length(extra_cols)) {
    audit[[length(audit) + 1L]] <- report(month, "schema", "extra_column_excluded",
                                         field = extra_cols)
    dt[, (extra_cols) := NULL]
  }
  setcolorder(dt, names(types))

  # Only core fees are required; missing optional fees remain NA.
  fee_fields <- c(core_fee_fields, optional_fee_fields)
  fee_audit <- lapply(fee_fields, function(nm) {
    report(month, "quality", "fee_missing_or_invalid", sum(is.na(dt[[nm]])),
           nm, if (nm %in% core_fee_fields) "required" else "optional")
  })
  missing_fee <- is.na(dt$fare_amount) | is.na(dt$total_amount)
  fee_audit[[length(fee_audit) + 1L]] <- report(
    month, "quality", "rows_with_missing_or_invalid_fee", sum(missing_fee),
    detail = "core fees only")

  # Count row removal reasons in priority order (no double counting).
  duration <- as.numeric(difftime(dt$tpep_dropoff_datetime,
                                  dt$tpep_pickup_datetime, units = "mins"))
  reason <- rep("keep", n_raw)
  mark <- function(condition, label) {
    reason[which(reason == "keep" & condition)] <<- label
  }
  mark(is.na(duration), "missing_or_invalid_datetime")
  mark(duration < 0, "dropoff_before_pickup")
  mark(format(dt$tpep_pickup_datetime, "%Y-%m", tz = "UTC") != month,
       "pickup_outside_file_month")
  mark(!dt$pulocationid %in% 1:263, "missing_or_non_geographic_pickup_zone")
  mark(dt$payment_type %in% 6L, "voided_trip")
  mark(is.na(dt$total_amount), "missing_or_invalid_total_amount")
  mark(is.na(dt$fare_amount), "missing_or_invalid_fare_amount")
  mark(dt$total_amount < 0, "negative_total_amount")
  mark(dt$trip_distance == 0, "zero_trip_distance")
  mark(duration == 0, "zero_trip_duration")
  mark(duplicates, "exact_duplicate")
  reasons <- c("missing_or_invalid_datetime", "dropoff_before_pickup",
               "pickup_outside_file_month", "missing_or_non_geographic_pickup_zone",
               "voided_trip", "missing_or_invalid_total_amount",
               "missing_or_invalid_fare_amount", "negative_total_amount",
               "zero_trip_distance", "zero_trip_duration", "exact_duplicate")
  removed <- report(month, "rows", paste0("removed_", reasons),
                    as.numeric(table(factor(reason, levels = reasons))))
  duplicate_count <- sum(duplicates)
  filter_audit <- report(month, "quality",
    c("raw_negative_total", "raw_zero_distance", "raw_zero_duration"),
    c(sum(dt$total_amount < 0, na.rm = TRUE),
      sum(dt$trip_distance == 0, na.rm = TRUE),
      sum(duration == 0, na.rm = TRUE)))
  dt[, trip_duration_min := duration]
  dt <- dt[reason == "keep"]

  # Correct invalid optional values without discarding valid pickup records.
  invalid <- list(
    vendorid = !is.na(dt$vendorid) & !dt$vendorid %in% c(1L, 2L, 6L, 7L),
    passenger_count = !is.na(dt$passenger_count) & dt$passenger_count < 0,
    trip_distance = !is.na(dt$trip_distance) & dt$trip_distance < 0,
    ratecodeid = !is.na(dt$ratecodeid) & !dt$ratecodeid %in% c(1:6, 99),
    store_and_fwd_flag = !is.na(dt$store_and_fwd_flag) &
      !dt$store_and_fwd_flag %in% c("Y", "N"),
    dolocationid = !is.na(dt$dolocationid) & !dt$dolocationid %in% 1:265,
    payment_type = !is.na(dt$payment_type) & !dt$payment_type %in% 0:6
  )
  fixed <- lapply(names(invalid), function(nm) {
    idx <- which(invalid[[nm]])
    if (length(idx)) set(dt, i = idx, j = nm, value = NA)
    report(month, "quality", "invalid_value_to_na", length(idx), nm)
  })

  # Flag plausible but suspicious values for later model-specific decisions.
  flagged <- c(zero_duration = sum(dt$trip_duration_min == 0, na.rm = TRUE),
               duration_over_180_min = sum(dt$trip_duration_min > 180, na.rm = TRUE),
               zero_distance = sum(dt$trip_distance == 0, na.rm = TRUE),
               distance_over_100_miles = sum(dt$trip_distance > 100, na.rm = TRUE),
               speed_over_100_mph = sum(dt$trip_duration_min > 0 &
                 dt$trip_distance * 60 > 100 * dt$trip_duration_min, na.rm = TRUE),
               zero_passengers = sum(dt$passenger_count == 0, na.rm = TRUE),
               passengers_over_6 = sum(dt$passenger_count > 6, na.rm = TRUE),
               negative_fare = sum(dt$fare_amount < 0, na.rm = TRUE),
               negative_total = sum(dt$total_amount < 0, na.rm = TRUE),
               unknown_or_outside_dropoff = sum(dt$dolocationid %in% c(264L, 265L)))
  n_clean <- nrow(dt)
  final_missing <- report(month, "missing", "clean_missing",
                          vapply(dt, function(x) sum(is.na(x)), numeric(1)), names(dt))
  totals <- report(month, "rows",
                   c("raw_rows", "clean_rows", "removed_rows", "retention_pct",
                     "exact_duplicate_candidates"),
                   c(n_raw, n_clean, n_raw - n_clean,
                     if (n_raw) 100 * n_clean / n_raw else NA_real_, duplicate_count))

  # Export local clock strings explicitly; CSV has no stored column types.
  for (nm in c("tpep_pickup_datetime", "tpep_dropoff_datetime")) {
    set(dt, j = nm, value = format(dt[[nm]], "%Y-%m-%d %H:%M:%OS6", tz = "UTC"))
  }
  fwrite(dt, file.path("data_processed", sub("\\.parquet$", ".csv", basename(file))),
         na = "NA")
  message("  Rows: ", n_raw, " -> ", n_clean)
  rbindlist(c(list(totals, removed), audit, fee_audit, fixed,
              list(filter_audit, report(month, "quality", names(flagged), unname(flagged)), final_missing)))
}

selected <- if (is.null(test_month)) seq_along(files) else which(months %in% test_month)
if (!length(selected)) stop("Requested test month not found.")
summary_path <- file.path("result", "01_DataClearning_Summary.csv")
missing_months <- setdiff(expected, months)
if (length(missing_months)) {
  warning("Missing monthly files: ", paste(missing_months, collapse = ", "))
}
# Write each successful month to the summary; a new run starts a new summary.
if (file.exists(summary_path)) file.remove(summary_path)
inventory <- report(expected, "inventory", "file_present", as.integer(expected %in% months))
fwrite(inventory, summary_path, na = "NA")
for (i in selected) {
  result <- clean_month(files[i], months[i])
  fwrite(result, summary_path, append = TRUE, col.names = FALSE, na = "NA")
  gc(verbose = FALSE)
}
message("Finished ", length(selected), " month(s). Summary: ", summary_path)
