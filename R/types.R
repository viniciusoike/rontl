# Column types ---------------------------------------------------------------

to_integer <- function(x) {
  # Ids beyond R's integer range stay as doubles instead of turning into NA.
  x <- as.numeric(x)
  if (any(abs(x) > .Machine$integer.max, na.rm = TRUE)) {
    return(x)
  }
  return(as.integer(x))
}

# The API sends local clock times without a time zone. UTC keeps them as sent;
# a Brazilian zone would drop hours skipped by daylight saving time.
to_datetime <- function(x) {
  datetime <- as.POSIXct(
    as.character(x),
    tz = "UTC",
    format = "%Y-%m-%d %H:%M:%OS"
  )
  return(datetime)
}

to_date <- function(x) {
  return(as.Date(as.character(x), format = "%Y-%m-%d"))
}

# SQL types seen in the API and the function that converts each one. The API
# sends `numeric` as JSON strings and `bigint` as JSON numbers. Times of day
# stay as text.
type_parsers <- list(
  "integer" = to_integer,
  "smallint" = to_integer,
  "bigint" = as.numeric,
  "numeric" = as.numeric,
  "double precision" = as.numeric,
  "real" = as.numeric,
  "character varying" = as.character,
  "character" = as.character,
  "text" = as.character,
  "time without time zone" = as.character,
  "date" = to_date,
  "timestamp" = to_datetime,
  "timestamp without time zone" = to_datetime
)

#' Convert columns to the types declared by the API
#'
#' @param dat Data frame of parsed JSON. Zero rows and missing columns are
#'   fine: every column in `types` is returned.
#' @param types Named character vector, from column name to SQL type.
#' @return A tibble with the columns of `types`, in that order. Columns of an
#'   unknown type keep the type given by the JSON parser.
#' @noRd
parse_types <- function(dat, types) {
  columns <- lapply(names(types), function(name) {
    values <- dat[[name]]
    if (is.null(values)) {
      values <- rep(NA, nrow(dat))
    }
    parser <- type_parsers[[types[[name]]]]
    if (types[[name]] == "bigint") {
      warn_precision(values, name)
    }
    return(if (is.null(parser)) values else parser(values))
  })
  names(columns) <- names(types)
  return(tibble::new_tibble(columns, nrow = nrow(dat)))
}

#' Warn about whole numbers too large for a double to hold exactly
#' @noRd
warn_precision <- function(values, column) {
  if (any(abs(as.numeric(values)) >= 2^53, na.rm = TRUE)) {
    cli::cli_warn(
      c(
        "Some values of {.field {column}} have too many digits for R to store exactly.",
        "i" = "Do not use this column to match or count records."
      ),
      class = "transportebr_warning_precision",
      call = NULL
    )
  }
  return(invisible(values))
}

#' Numbers as plain digits: no exponent, and a point as the decimal mark
#'
#' Uses the fewest digits, from 15 to 17, that read back as the same number.
#' @noRd
number_to_text <- function(x) {
  text <- vapply(
    x,
    \(value) {
      for (digits in 15:17) {
        text <- format(
          value,
          scientific = FALSE,
          digits = digits,
          decimal.mark = "."
        )
        if (identical(as.numeric(text), as.numeric(value))) {
          break
        }
      }
      return(text)
    },
    character(1)
  )
  return(text)
}
