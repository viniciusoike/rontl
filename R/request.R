# Requests -------------------------------------------------------------------

ontl_base_url <- "https://ontl-apim.infrasa.gov.br"

#' Send a request to the ONTL API
#'
#' The single place for the base URL, user agent, timeout, throttling,
#' retries and error translation.
#'
#' @param path Path below the base URL.
#' @param query Named list of query parameters. Vectors are sent as repeated
#'   parameters.
#' @param simplify Passed to [jsonlite::parse_json()]: `TRUE` turns arrays of
#'   records into data frames.
#' @param call Environment of the exported function, for error messages.
#' @return The parsed JSON body.
#' @noRd
ontl_request <- function(
  path,
  query = list(),
  simplify = FALSE,
  call = rlang::caller_env()
) {
  req <- build_request(path, query, call)
  resp <- with_connection_error(httr2::req_perform(req), call)
  check_status(resp, call)
  body <- parse_body(resp, simplify, call)
  return(body)
}

#' Translate connection failures into a transportebr error
#' @noRd
with_connection_error <- function(expr, call) {
  resp <- rlang::try_fetch(
    expr,
    httr2_failure = function(cnd) {
      cli::cli_abort(
        c(
          "Could not reach the ONTL server.",
          "i" = "Check your internet connection, or try again later."
        ),
        class = "transportebr_error_connection",
        parent = cnd,
        call = call
      )
    }
  )
  return(resp)
}

#' Build a request without sending it
#' @noRd
build_request <- function(path, query, call) {
  # The server allows 60 requests per minute. One token at a time spaces
  # requests evenly, so a long download never sends a burst.
  pace <- 60 / requests_per_minute(call)
  req <- httr2::request(ontl_base_url) |>
    httr2::req_url_path_append(path) |>
    httr2::req_url_query(!!!query, .multi = "explode") |>
    httr2::req_user_agent("R data client (httr2)") |>
    httr2::req_timeout(120)
  req <- req |>
    httr2::req_throttle(capacity = 1, fill_time_s = pace) |>
    httr2::req_retry(
      max_tries = 4,
      retry_on_failure = TRUE,
      is_transient = is_transient,
      after = function(resp) retry_delay(resp, pace),
      backoff = function(tries) retry_backoff(tries, pace)
    ) |>
    httr2::req_error(is_error = function(resp) FALSE)
  return(req)
}

#' Request rate, from the `transportebr.requests_per_minute` option
#' @noRd
requests_per_minute <- function(call) {
  rate <- getOption("transportebr.requests_per_minute", 50)
  ok <- is.numeric(rate) && length(rate) == 1 && is.finite(rate) && rate > 0
  if (!ok) {
    cli::cli_abort(
      "The {.code transportebr.requests_per_minute} option must be a positive number.",
      call = call
    )
  }
  return(rate)
}

is_transient <- function(resp) {
  return(httr2::resp_status(resp) %in% c(429, 502, 503, 504))
}

#' Seconds to wait before a retry, when the server says how long
#'
#' httr2 throttles the first attempt only, so retries apply the pace here.
#' @return Seconds, or `NA` to use `retry_backoff()`.
#' @noRd
retry_delay <- function(resp, pace) {
  return(max(httr2::resp_retry_after(resp), pace))
}

#' Seconds to wait before a retry, when the server does not say
#' @noRd
retry_backoff <- function(tries, pace) {
  return(max(stats::runif(1, min = 1, max = 2^tries), pace))
}

# Responses ------------------------------------------------------------------

#' Turn HTTP errors into cli errors
#' @noRd
check_status <- function(resp, call) {
  status <- httr2::resp_status(resp)
  if (status < 400) {
    return(invisible(resp))
  }
  if (status == 404) {
    cli::cli_abort(
      "The ONTL server found nothing at this address (HTTP 404).",
      class = "transportebr_error_not_found",
      call = call
    )
  }
  if (status == 429) {
    cli::cli_abort(
      c(
        "The ONTL server received too many requests (HTTP 429).",
        "i" = "Wait a minute, or lower {.code options(transportebr.requests_per_minute = )}."
      ),
      class = "transportebr_error_rate_limit",
      call = call
    )
  }
  detail <- server_message(resp)
  if (status == 400 && grepl("filtro", if (is.null(detail)) "" else detail)) {
    cli::cli_abort(
      "ONTL requires at least one filter for this dataset.",
      class = "transportebr_error_filter_required",
      call = call
    )
  }
  if (status == 414) {
    cli::cli_abort(
      c(
        "The query is too long for the ONTL server (HTTP 414).",
        "i" = "Split long vectors of filter values into several calls."
      ),
      class = "transportebr_error_http",
      call = call
    )
  }
  cli::cli_abort(
    c(
      "The ONTL server returned an error (HTTP {status}).",
      "x" = if (!is.null(detail)) "Server message: {detail}"
    ),
    class = "transportebr_error_http",
    call = call
  )
}

#' The API's own error message, or `NULL` for HTML error pages
#' @noRd
server_message <- function(resp) {
  body <- tryCatch(
    jsonlite::parse_json(httr2::resp_body_string(resp)),
    error = function(cnd) NULL
  )
  message <- if (is.list(body)) body$error
  return(if (rlang::is_string(message)) message)
}

#' Parse a successful response
#' @noRd
parse_body <- function(resp, simplify, call) {
  body <- tryCatch(
    jsonlite::parse_json(
      httr2::resp_body_string(resp),
      simplifyVector = simplify
    ),
    error = function(cnd) abort_response(call, parent = cnd)
  )
  return(body)
}

#' Error for a response the package does not understand
#' @noRd
abort_response <- function(call, parent = NULL) {
  cli::cli_abort(
    c(
      "The ONTL server sent a response that transportebr does not understand.",
      "i" = "The site may be under maintenance, or the API may have changed."
    ),
    class = "transportebr_error_response",
    parent = parent,
    call = call
  )
}
