library(shiny)
library(data.table)

source("app/R/modules/mod_mapping.R")
source("app/R/modules/mod_prepare.R")
source("app/R/helpers/help.R")

csv <- paste(
  "Station name,Date (UTC),Date -Time,Month,Day,Temp,Rh,Wspd,Rn_1",
  "Example,2026-05-02T04:00:00Z,2026-05-01,5,1,10,40,5,0",
  "Example,2026-05-02T05:00:00Z,2026-05-01,5,1,11,41,6,0",
  "Example,2026-05-02T06:00:00Z,2026-05-02,5,2,12,42,7,0",
  "Example,2026-05-02T07:00:00Z,2026-05-02,5,2,13,43,8,0",
  sep = "\n"
)
weather <- fread(text = csv)

mapping_session <- MockShinySession$new()
messages <- list()
mapping_session$sendInputMessage <- function(inputId, message) {
  messages[[inputId]] <<- message
}
testServer(mod_mapping_server, session = mapping_session, args = list(
  tr = identity, lang = reactive("en"),
  cols = reactive(names(weather)), df = reactive(weather)
), {
  session$setInputs(
    col_datetime = "", col_id = "", col_date = "", col_time = "",
    col_year = "", col_month = "", col_day = "", col_hour = "",
    col_temp = "", col_rh = "", col_ws = "", col_rain = "", col_solrad = ""
  )
  session$flushReact()
  stopifnot(identical(messages$col_datetime$value, "Date (UTC)"))
})

roles <- c("datetime", "year", "month", "day", "hour", "id",
           "temp", "rh", "ws", "rain", "date", "time", "lat", "lon", "solrad")
mapping <- setNames(lapply(roles, function(role) reactive("")), paste0("col_", roles))
mapping$col_datetime <- reactive("Date (UTC)")
mapping$col_id <- reactive("Station name")
mapping$col_temp <- reactive("Temp")
mapping$col_rh <- reactive("Rh")
mapping$col_ws <- reactive("Wspd")
mapping$col_rain <- reactive("Rn_1")
mapping$manual_lat <- reactive(53)
mapping$manual_lon <- reactive(-118)
mapping$ready <- reactive(TRUE)
raw <- reactiveVal(NULL)
zone <- "Etc/GMT+6"

testServer(mod_prepare_server, args = list(
  raw_file = raw, mapping = mapping,
  tz = list(tz_ready = reactive(TRUE), tz_use = reactive(zone),
            tz_offset_policy = reactive("std")),
  filter = list(start_date = reactive(NULL)), notify = FALSE
), {
  stopifnot(identical(guess_datetime_col(weather), "Date (UTC)"))
  typed <- data.table(observed_at = weather[["Date (UTC)"]])
  stopifnot(identical(guess_datetime_col(typed), "observed_at"))
  expected <- as.POSIXct(weather[["Date (UTC)"]])
  parsed <- parse_char_timestamp(
    c("2026-05-02T04:00:00Z", "2026-05-02T04:00:00+00:00",
      "2026-05-01T22:00:00-0600", "2026-05-01 22:00:00",
      "2026/05/01 22:00", "2026-05-01 22:00:00 (local)",
      NA, "invalid"), zone
  )
  stopifnot(
    all(as.numeric(parsed[1:6]) == as.numeric(expected[1])),
    all(is.na(parsed[7:8]))
  )
  stopifnot(length(parse_char_timestamp(character(), zone)) == 0)

  for (as_text in c(FALSE, TRUE)) {
    input_data <- copy(weather)
    if (as_text) input_data[, `Date (UTC)` := format(`Date (UTC)`, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")]
    detected <- detect_resolution(copy(input_data), zone)
    stopifnot(identical(detected$kind, "hourly"), isTRUE(detected$seq_ok))
    canonical <- apply_mapping_to_canonical(copy(input_data), mapping, zone)
    canonical <- canonize_time_columns(canonical, zone, resolve_cols(canonical))
    stopifnot(
      identical(as.numeric(canonical$timestamp), as.numeric(expected)),
      identical(canonical$hour, c(22L, 23L, 0L, 1L)),
      identical(canonical$day, c(1L, 1L, 2L, 2L))
    )
  }

  split <- data.table(year = 2026L, month = 5L, day = c(1L, 1L, 2L, 2L),
                      hour = c(22L, 23L, 0L, 1L))
  stopifnot(isTRUE(detect_resolution(copy(split), zone)$seq_ok))
  split <- canonize_time_columns(split, zone, resolve_cols(split))
  stopifnot(identical(as.numeric(split$timestamp), as.numeric(expected)))
  date_time <- data.table(
    date = as.Date(c("2026-05-01", "2026-05-01", "2026-05-02", "2026-05-02")),
    time = c("22:00", "23:00", "00:00", "01:00")
  )
  separate_mapping <- mapping
  separate_mapping$col_datetime <- reactive("")
  separate_mapping$col_date <- reactive("date")
  separate_mapping$col_time <- reactive("time")
  date_time <- apply_mapping_to_canonical(date_time, separate_mapping, zone)
  stopifnot(identical(as.numeric(date_time$timestamp), as.numeric(expected)))

  missing_hour <- weather[-c(2, 3)]
  stopifnot(identical(detect_resolution(copy(missing_hour), zone)$seq_ok, FALSE))
  invalid <- copy(weather)
  invalid[, `Date (UTC)` := c("invalid", rep("2026-05-02T04:00:00Z", 3))]
  stopifnot(identical(detect_resolution(invalid, zone)$seq_ok, FALSE))

  session$flushReact()
  raw(copy(weather))
  session$flushReact()
  session$elapse(1000)
  session$flushReact()
  out <- raw_like_rv()
  stopifnot(
    nrow(out) == nrow(weather),
    identical(as.numeric(out$timestamp), as.numeric(expected)),
    identical(out$temp, as.numeric(weather$Temp)),
    identical(out$hour, c(22L, 23L, 0L, 1L)),
    identical(meta_rv()$converted, FALSE),
    identical(meta_rv()$failed, FALSE)
  )

  raw(copy(missing_hour))
  session$flushReact()
  session$elapse(1000)
  session$flushReact()
  stopifnot(!is.null(gap_observer_rv()))

  raw(copy(invalid))
  session$flushReact()
  session$elapse(1000)
  session$flushReact()
  stopifnot(isTRUE(meta_rv()$failed), nrow(raw_like_rv()) == 0L)

  sample_path <- commandArgs(trailingOnly = TRUE)
  if (length(sample_path)) {
    sample <- fread(sample_path[1])
    expected_sample <- as.numeric(sample[["Date (UTC)"]])
    raw(sample)
    session$flushReact()
    session$elapse(1000)
    session$flushReact()
    out <- raw_like_rv()
    stopifnot(
      nrow(out) == nrow(sample),
      identical(as.numeric(out$timestamp), expected_sample),
      identical(meta_rv()$converted, FALSE),
      identical(meta_rv()$failed, FALSE)
    )
  }
})

cat("CSV datetime regression tests passed.\n")
