library(shiny)
library(data.table)
library(lubridate)

# Match the app's model source order.
for (file in c("util_vectorized.R", "NG_FWI_vectorized.R", "make_hourly.r",
               "make_minmax.r", "NG_FWI.r", "util.r")) {
  source(file.path("app", "ng", file))
}
for (file in c("mod_utils.R", "mod_upload.R", "mod_mapping.R",
               "mod_prepare.R", "mod_engine.R")) {
  source(file.path("app", "R", "modules", file))
}
source("app/R/helpers/help.R")

prf_location <- fread("test_inputs/wx_prf.csv", nrows = 1L)[, .(lat, long)]

test_input_file <- function(path) {
  uploaded <- NULL
  testServer(mod_upload_server, args = list(tr = identity, lang = reactive("en")), {
    session$setInputs(has_header = TRUE, csv = data.frame(
      name = basename(path), size = file.info(path)$size,
      type = "text/csv", datapath = normalizePath(path)
    ))
    uploaded <<- copy(raw_file())
  })
  stopifnot(nrow(uploaded) > 0L)

  roles <- paste0("col_", c("datetime", "id", "date", "time", "year",
                            "month", "day", "hour", "temp", "rh", "ws", "rain", "solrad"))
  mapping_session <- MockShinySession$new()
  updates <- list()
  mapping_session$sendInputMessage <- function(inputId, message) {
    if (!is.null(message$value)) updates[[inputId]] <<- message$value
  }
  selected <- NULL
  testServer(mod_mapping_server, session = mapping_session, args = list(
    tr = identity, lang = reactive("en"),
    cols = reactive(names(uploaded)), df = reactive(uploaded)
  ), {
    do.call(session$setInputs, c(setNames(rep(list(""), length(roles)), roles),
                                list(manual_lat = 55, manual_lon = -120)))
    session$flushReact()
    updates$manual_lat <- as.numeric(updates$manual_lat)
    updates$manual_lon <- as.numeric(updates$manual_lon)
    if (grepl("^wx_prf_nolatlong", basename(path))) {
      updates$manual_lat <- prf_location$lat
      updates$manual_lon <- prf_location$long
    }
    do.call(session$setInputs, updates)
    session$flushReact()
    stopifnot(isTRUE(mapping_ready()))
    selected <<- c(lapply(roles, function(role) input[[role]]),
                   list(input$manual_lat, input$manual_lon))
    names(selected) <<- c(roles, "manual_lat", "manual_lon")
  })
  # Supply the original PRF location to its coordinate-free variants. Razorback
  # uses the app's defaults as test-only coordinates, not verified station data.
  mapping <- lapply(selected, function(value) reactive(value))
  mapping$ready <- reactive(TRUE)
  zone <- if (grepl("JAWO|Razorback", basename(path))) "Etc/GMT+6" else "Etc/GMT+5"
  tz <- list(tz_ready = reactive(TRUE), tz_use = reactive(zone),
             tz_offset_policy = reactive("std"))
  filt <- list(start_date = reactive(NULL))
  raw <- reactiveVal(NULL)
  prepared <- NULL
  meta <- NULL
  gap_policy <- "none"
  testServer(mod_prepare_server, args = list(
    raw_file = raw, mapping = mapping, tz = tz, filter = filt, notify = FALSE
  ), {
    session$flushReact()
    raw(copy(uploaded))
    session$flushReact()
    session$elapse(1000)
    session$flushReact()
    if (!is.null(gap_observer_rv())) {
      gap_policy <<- "fill_gaps"
      session$setInputs(gap_policy = "fill_gaps", apply_gap_policy = 1L)
      session$flushReact()
    }
    stopifnot(!isTRUE(meta_rv()$failed))
    prepared <<- copy(raw_like_rv())
    meta <<- meta_rv()
    stopifnot(!is.null(prepared), nrow(prepared) > 0L)
  })

  if (identical(meta$kind, "hourly")) {
    parts <- unlist(selected[c("col_year", "col_month", "col_day", "col_hour")])
    if (all(nzchar(parts))) {
      observed_time <- as.POSIXct(sprintf(
        "%04d-%02d-%02d %02d:00:00",
        uploaded[[parts[1]]], uploaded[[parts[2]]],
        uploaded[[parts[3]]], uploaded[[parts[4]]]
      ), tz = zone)
    } else {
      observed_time <- as.POSIXct(uploaded[[selected$col_datetime]], tz = zone)
    }
    observed <- data.table(
      id = if (nzchar(selected$col_id)) uploaded[[selected$col_id]] else "STN",
      timestamp = as.numeric(observed_time),
      temp = uploaded[[selected$col_temp]], rh = uploaded[[selected$col_rh]],
      ws = uploaded[[selected$col_ws]], prec = uploaded[[selected$col_rain]]
    )
    station_ids <- unique(na.omit(observed$id[nzchar(observed$id)]))
    if (length(station_ids) == 1L) {
      observed[is.na(id) | !nzchar(id), id := station_ids[1]]
    }
    actual <- copy(prepared)[, timestamp := as.numeric(timestamp)]
    matched <- actual[observed, on = .(id, timestamp)]
    for (column in c("temp", "rh", "ws", "prec")) {
      difference <- all.equal(matched[[column]], observed[[column]])
      if (!isTRUE(difference)) {
        stop("Observed ", column, " changed: ", paste(difference, collapse = "; "),
             "; unmatched rows: ", sum(is.na(matched$temp)))
      }
    }
    if (identical(gap_policy, "none")) stopifnot(nrow(prepared) == nrow(uploaded))
  } else {
    stopifnot(identical(meta$kind, "daily_one_hour"),
              nrow(prepared) == 24L * nrow(uploaded))
  }
  stopifnot(
    all(prepared$year == as.integer(format(prepared$timestamp, "%Y", tz = zone))),
    all(prepared$month == as.integer(format(prepared$timestamp, "%m", tz = zone))),
    all(prepared$day == as.integer(format(prepared$timestamp, "%d", tz = zone))),
    all(prepared$hour == as.integer(format(prepared$timestamp, "%H", tz = zone)))
  )

  result <- NULL
  shaped <- NULL
  run <- reactiveVal(0L)
  testServer(mod_engine_server, args = list(
    raw_hourly = reactive(prepared), mapping = mapping, tz = tz, filt = filt,
    init = list(ffmc0 = reactive(85), dmc0 = reactive(6), dc0 = reactive(15),
                calc_fwi87 = reactive(FALSE)),
    tr = function(key, ...) key, run_click = run, enable_cache = FALSE
  ), {
    session$flushReact()
    run(1L)
    session$flushReact()
    shaped <<- copy(shaped_input()$inputs)
    result <<- copy(run_model())
  })
  indices <- c("ffmc", "dmc", "dc", "isi", "bui", "fwi", "dsr", "gfmc", "gsi", "gfwi")
  stopifnot(
    nrow(result) == nrow(prepared),
    all(indices %in% names(result)),
    all(vapply(result[, ..indices], function(x) all(is.finite(x)), logical(1))),
    all(result$ffmc >= 0 & result$ffmc <= 101),
    all(vapply(result[, ..indices], function(x) all(x >= 0), logical(1))),
    uniqueN(result$id) == uniqueN(prepared$id),
    identical(sort(as.numeric(result$timestamp)), sort(as.numeric(prepared$timestamp)))
  )
  for (station in unique(result$id)) {
    times <- sort(as.numeric(result[id == station]$timestamp))
    stopifnot(all(diff(times) == 3600))
  }
  reference <- hFWI(copy(shaped), timezone = tz_standard_offset_hours(zone),
                    ffmc_old = 85, dmc_old = 6, dc_old = 15, silent = TRUE)
  rounded_reference <- as.data.table(reference)[, ..indices]
  digits <- c(ffmc = 1, dmc = 1, dc = 0, isi = 1, bui = 1, fwi = 1, dsr = 1,
              gfmc = 2, gsi = 2, gfwi = 2)
  for (column in indices) {
    stopifnot(identical(result[[column]], round(rounded_reference[[column]], digits[[column]])))
  }
  list(
    summary = data.table(file = basename(path), rows_in = nrow(uploaded),
                         kind = meta$kind, rows_out = nrow(result),
                         gap_policy = gap_policy,
                         stations = uniqueN(result$id), min_fwi = min(result$fwi),
                         max_fwi = max(result$fwi), status = "PASS", error = ""),
    prepared = prepared, shaped = shaped, result = result
  )
}

paths <- sort(list.files("test_inputs", full.names = TRUE, pattern = "\\.(csv|txt)$"))
stopifnot(length(paths) > 0L)
runs <- setNames(vector("list", length(paths)), basename(paths))
summaries <- vector("list", length(paths))
for (i in seq_along(paths)) {
  cat("\nTesting", basename(paths[i]), "\n")
  tryCatch({
    runs[[i]] <- test_input_file(paths[i])
    summaries[[i]] <- runs[[i]]$summary
  }, error = function(e) {
    summaries[[i]] <<- data.table(file = basename(paths[i]), status = "FAIL",
                                 error = conditionMessage(e))
    message("[FAIL] ", basename(paths[i]), ": ", conditionMessage(e))
  })
}
summary <- rbindlist(summaries, fill = TRUE)
print(summary)
stopifnot(all(summary$status == "PASS"))
comparison_columns <- c("timestamp", "temp", "rh", "ws", "prec",
                        "ffmc", "dmc", "dc", "isi", "bui", "fwi", "dsr", "gfwi")
baseline <- runs[["wx_prf.csv"]]$result
for (variant in c("wx_prf_blanklines.csv", "wx_prf_reverse.csv", "wx_prf_noid.csv",
                  "wx_prf_nolatlong.csv", "wx_prf_nolatlongid.txt")) {
  stopifnot(isTRUE(all.equal(baseline[, ..comparison_columns],
                             runs[[variant]]$result[, ..comparison_columns])))
}
multi <- runs[["wx_prf_multistation.csv"]]$result
for (station in unique(multi$id)) {
  stopifnot(isTRUE(all.equal(baseline[, ..comparison_columns],
                             multi[id == station, ..comparison_columns])))
}
stopifnot(isTRUE(all.equal(runs[["Razorback_FOBS_May1toMay5 1 (1).csv"]]$result,
                           runs[["Razorback_FOBS_May1toMay5 1.csv"]]$result)))
cat("\nAll input files produced finite FWI25 results.\n")
