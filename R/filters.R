# Filters --------------------------------------------------------------------

#' Filters must be named, once each
#' @noRd
check_filter_names <- function(filters, call = rlang::caller_env()) {
  if (length(filters) > 0 && !rlang::is_named(filters)) {
    cli::cli_abort(
      "Filters in {.arg ...} must be named, as in {.code int_ano = 2025}.",
      call = call
    )
  }
  repeated <- unique(names(filters)[duplicated(names(filters))])
  if (length(repeated) > 0) {
    cli::cli_abort(
      c(
        "Each column can appear only once in {.arg ...}.",
        "x" = "Repeated: {.field {repeated}}.",
        "i" = "Use a vector to match several values, as in {.code int_ano = 2024:2025}."
      ),
      call = call
    )
  }
  return(invisible(filters))
}

#' Check filters against the dataset and write them as text
#'
#' The server ignores unknown columns and empty values, and fails with an
#' uninformative error on values of the wrong type, so all three are caught
#' here.
#'
#' @param filters Named list of vectors.
#' @param types Named character vector, from column name to SQL type.
#' @return A named list of character vectors without repeated values.
#' @noRd
format_filters <- function(filters, types, call = rlang::caller_env()) {
  unknown <- setdiff(names(filters), names(types))
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "This dataset has no column{?s} {.field {unknown}}.",
        "i" = "Columns: {.field {names(types)}}."
      ),
      call = call
    )
  }
  formatted <- lapply(names(filters), function(column) {
    values <- format_filter(filters[[column]], types[[column]], column, call)
    return(unique(values))
  })
  names(formatted) <- names(filters)
  return(formatted)
}

format_filter <- function(x, type, column, call) {
  if (is.factor(x)) {
    x <- as.character(x)
  }
  if (length(x) == 0 || anyNA(x) || any(!nzchar(trimws(x)))) {
    cli::cli_abort(
      "The filter on {.field {column}} must have at least one value, and none missing or empty.",
      call = call
    )
  }
  is_date <- inherits(x, c("Date", "POSIXct"))
  if (!is.character(x) && !is.numeric(x) && !is_date) {
    cli::cli_abort(
      "The filter on {.field {column}} must be text, numbers or dates, not {.obj_type_friendly {x}}.",
      call = call
    )
  }

  if (type %in% c("integer", "smallint", "bigint")) {
    return(format_numbers(x, whole = TRUE, column, call))
  }
  if (type %in% c("numeric", "double precision", "real")) {
    return(format_numbers(x, whole = FALSE, column, call))
  }
  if (type == "date" || startsWith(type, "timestamp")) {
    return(format_dates(x, type, column, call))
  }
  if (startsWith(type, "time ")) {
    return(format_times(x, column, call))
  }
  if (is.numeric(x) && !is_date) {
    return(number_to_text(x))
  }
  # The server trims spaces around values.
  return(enc2utf8(trimws(as.character(x))))
}

format_numbers <- function(x, whole, column, call) {
  is_date <- inherits(x, c("Date", "POSIXct"))
  if (is.character(x)) {
    # Text is sent as written, so that long numbers keep every digit.
    text <- trimws(x)
    pattern <- if (whole) "^-?[0-9]+$" else "^-?[0-9]+([.][0-9]+)?$"
    ok <- all(grepl(pattern, text))
  } else {
    ok <- !is_date && all(is.finite(x)) && (!whole || all(x == round(x)))
  }
  if (!ok) {
    kind <- if (whole) "whole numbers" else "numbers"
    cli::cli_abort(
      "The filter on {.field {column}} takes {kind}, not {.val {as.character(x)}}.",
      call = call
    )
  }
  return(if (is.character(x)) text else number_to_text(x))
}

format_dates <- function(x, type, column, call) {
  if (inherits(x, "POSIXct") && type != "date") {
    return(datetime_to_text(x))
  }
  if (inherits(x, c("Date", "POSIXct"))) {
    return(format(x, "%Y-%m-%d"))
  }
  x <- trimws(as.character(x))
  is_day <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)
  is_moment <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2} ", x) &
    is_time(substring(x, 12))
  ok <- (is_day | is_moment) & !is.na(to_date(substring(x, 1, 10)))
  if (!all(ok)) {
    cli::cli_abort(
      c(
        "The filter on {.field {column}} takes dates, not {.val {x[!ok]}}.",
        "i" = "Use {.cls Date} objects or text such as {.val 2025-01-31}."
      ),
      call = call
    )
  }
  return(x)
}

#' Is this text a time of day, from 00:00:00 to 23:59:59.999...?
#' @noRd
is_time <- function(x) {
  return(grepl("^([01][0-9]|2[0-3])(:[0-5][0-9]){2}([.][0-9]+)?$", x))
}

format_times <- function(x, column, call) {
  x <- trimws(as.character(x))
  ok <- is_time(x)
  if (!all(ok)) {
    cli::cli_abort(
      "The filter on {.field {column}} takes times such as {.val 12:40:00}, not {.val {x[!ok]}}.",
      call = call
    )
  }
  return(x)
}

#' Timestamps as text, with fractional seconds when there are any
#'
#' `format()` truncates fractions, which turns .107 into .106, so the
#' microseconds are rounded here.
#' @noRd
datetime_to_text <- function(x) {
  seconds <- floor(as.numeric(x))
  micros <- round((as.numeric(x) - seconds) * 1e6)
  whole <- .POSIXct(seconds + micros %/% 1e6, tz = attr(x, "tzone"))
  fraction <- sub("0+$", "", sprintf(".%06d", as.integer(micros %% 1e6)))
  text <- paste0(format(whole, "%Y-%m-%d %H:%M:%S"), fraction)
  return(sub("[.]$", "", text))
}
