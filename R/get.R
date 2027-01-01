# Rows -----------------------------------------------------------------------

# The server's own maximum.
max_per_page <- 1000

#' Download rows of a dataset
#'
#' Filters the dataset on the server and downloads the matching rows. The API
#' requires at least one filter.
#'
#' Each request returns up to 1,000 rows. The server accepts 60 requests per
#' minute, so transportebr spaces them at 50 per minute by default, or about
#' 50,000 rows per minute. Set `options(transportebr.requests_per_minute = )`
#' to change the pace. For the full history of a large dataset, check whether
#' the catalog lists a `bulk_file`.
#'
#' The API has no range filters. To select a period, pass every year, as in
#' `int_ano = 2020:2025`.
#'
#' @inheritParams tbr_meta
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> Filters, written as
#'   `column = value`. A vector matches any of its values, and filters on
#'   different columns must all match. Text is case-sensitive. Dates can be
#'   `Date` objects or `"YYYY-MM-DD"` strings. Find the columns with
#'   [tbr_meta()].
#' @param max_rows Maximum number of rows to return.
#' @param clean If `TRUE`, drop the type prefix from column names, so that
#'   `int_ano` becomes `ano`. Names that would repeat keep their prefix.
#'   Filters always use the original names.
#'
#' @return A tibble with one row per record, sorted by the dataset's id
#'   column. Datasets without an id, such as the yearbook, keep the server's
#'   order, and `tbr_get()` warns when they need more than one request. Column types follow the types listed by
#'   [tbr_meta()]. Timestamps are labelled UTC, but hold the clock time sent
#'   by the API, which does not state a time zone.
#' @export
#' @examplesIf interactive()
#' # Crashes on federal highway BR-116 in Ceará, in 2025
#' tbr_get(
#'   "dprf_acidenterodoviafederal",
#'   int_ano = 2025,
#'   vhr_uf = "CE",
#'   vhr_rodovia = "116"
#' )
#'
#' # Two years, first 100 rows
#' tbr_get("antt_pracaspedagio", int_ano = 2007:2008, max_rows = 100)
tbr_get <- function(slug, ..., max_rows = Inf, clean = FALSE) {
  check_slug(slug)
  check_max_rows(max_rows)
  check_flag(clean)
  filters <- rlang::list2(...)
  check_filter_names(filters)

  meta <- fetch_meta(slug)
  types <- stats::setNames(meta$type, meta$column)
  filters <- format_filters(filters, types)

  rows <- fetch_rows(slug, filters, types, max_rows)
  if (clean) {
    names(rows) <- clean_names(names(rows))
  }
  return(rows)
}

#' Request the pages of a query and bind them
#' @noRd
fetch_rows <- function(
  slug,
  filters,
  types,
  max_rows,
  call = rlang::caller_env()
) {
  query <- c(
    filter_params(filters),
    order_params(names(types)),
    per_page = min(max_rows, max_per_page)
  )
  request_page <- function(page) {
    result <- fetch_page(slug, query, page, types, call)
    check_applied(result$filters, filters, call)
    return(result)
  }
  first <- request_page(1)

  n_rows <- min(first$total, max_rows)
  n_pages <- ceiling(n_rows / first$per_page)
  if (first$total == 0) {
    inform_no_match()
  }
  if (n_pages <= 1) {
    pages <- list(first$rows)
  } else {
    inform_size(first$total, n_rows, n_pages)
    pages <- vector("list", n_pages)
    pages[[1]] <- first$rows
    cli::cli_progress_bar("Downloading pages", total = n_pages)
    cli::cli_progress_update()
    for (page in seq(2, n_pages)) {
      pages[[page]] <- request_page(page)$rows
      cli::cli_progress_update()
    }
  }

  rows <- do.call(rbind, pages)
  rows <- rows[seq_len(min(nrow(rows), max_rows)), ]
  check_rows(rows, n_rows, n_pages, id = query$order_by, call)
  return(rows)
}

#' Warn when the rows received may not be the ones that match
#'
#' Rows can shift between pages while ONTL updates a dataset, or when nothing
#' defines their order. The rows are kept, since a long download may still be
#' useful, but never without a warning.
#' @param id Name of the id column the query was sorted by, or `NULL`.
#' @noRd
check_rows <- function(rows, n_rows, n_pages, id, call) {
  if (n_pages > 1 && is.null(id)) {
    cli::cli_warn(
      c(
        "This dataset has no id column, so some rows may be repeated or missing.",
        "i" = "Use filters that match at most {max_per_page} rows per call to avoid this."
      ),
      class = "transportebr_warning_unsorted",
      call = call
    )
  }
  ids <- if (is.null(id)) integer() else rows[[id]]
  problem <- if (nrow(rows) != n_rows) {
    "Expected {n_rows} rows, but the server sent {nrow(rows)}."
  } else if (anyNA(ids) || is.unsorted(ids, strictly = TRUE)) {
    "The server sent repeated or unsorted records, so others may be missing."
  }
  if (!is.null(problem)) {
    cli::cli_warn(
      c(
        problem,
        "i" = "ONTL may have updated the dataset during the download. Try again."
      ),
      class = "transportebr_warning_incomplete",
      call = call
    )
  }
  return(invisible(rows))
}

#' Request one page
#' @return A list with the typed `rows` and, from the response metadata,
#'   `total`, `per_page` and the `filters` the server applied.
#' @noRd
fetch_page <- function(slug, query, page, types, call) {
  body <- rlang::try_fetch(
    ontl_request(
      c("api/public/datasets", slug),
      query = c(query, page = page),
      simplify = TRUE,
      call = call
    ),
    transportebr_error_filter_required = function(cnd) {
      abort_filter_required(names(types), call)
    },
    transportebr_error_not_found = function(cnd) abort_unavailable(slug, call)
  )
  meta <- body$meta
  ok <- is.numeric(meta$total) && is.numeric(meta$per_page)
  if (!ok) {
    abort_response(call)
  }
  # A page without rows is an empty JSON array, which parses to a list.
  dat <- if (is.data.frame(body$data)) body$data else data.frame()
  if (nrow(dat) > 0 && !all(names(types) %in% names(dat))) {
    abort_response(call)
  }
  result <- list(
    rows = parse_types(dat, types),
    total = meta$total,
    per_page = meta$per_page,
    filters = meta$filters
  )
  return(result)
}

#' Say that a query matched nothing, since a misspelled value looks the same
#' @noRd
inform_no_match <- function() {
  cli::cli_inform(c(
    "!" = "No rows match these filters.",
    "i" = "Text is case-sensitive. {.fun tbr_meta} shows a sample of how each column is written."
  ))
  return(invisible(NULL))
}

#' Announce the size of a query that needs several requests
#' @noRd
inform_size <- function(total, n_rows, n_pages) {
  number <- function(x) format(x, big.mark = ",", scientific = FALSE)
  minutes <- ceiling(
    n_pages / getOption("transportebr.requests_per_minute", 50)
  )
  cli::cli_inform(c(
    "i" = "Downloading {number(n_rows)} of {number(total)} matching rows in {number(n_pages)} requests.",
    "i" = if (minutes > 1) "This takes at least {minutes - 1} minute{?s}.",
    "i" = if (minutes > 5) {
      "Some datasets have a full-history file: see {.field bulk_file} in {.run transportebr::tbr_catalog()}."
    }
  ))
  return(invisible(NULL))
}

# Query parameters -----------------------------------------------------------

#' Name filters the way the API reads them
#'
#' `int_ano[]=2024&int_ano[]=2025` matches any of the values. Without the
#' brackets, the server keeps only the last one.
#' @noRd
filter_params <- function(filters) {
  several <- lengths(filters) > 1
  names(filters)[several] <- paste0(names(filters)[several], "[]")
  return(filters)
}

#' Sort by the id column, so that pages do not overlap
#'
#' Tables start with an integer id called `int_ida<table>`. Views have no id,
#' and keep the server's order.
#' @noRd
order_params <- function(columns) {
  if (!startsWith(columns[[1]], "int_ida")) {
    return(list())
  }
  return(list(order_by = columns[[1]], order_dir = "asc"))
}

#' Stop unless the server applied every filter
#'
#' The server ignores filters it does not understand, and then returns more
#' rows than asked for. Its response lists the filters it used.
#' @noRd
check_applied <- function(applied, filters, call) {
  same <- vapply(
    names(filters),
    \(column) setequal(as.character(applied[[column]]), filters[[column]]),
    logical(1)
  )
  if (!all(same)) {
    cli::cli_abort(
      c(
        "The ONTL server ignored the filter{?s} on {.field {names(filters)[!same]}}.",
        "i" = "The rows it returned do not match your query, so transportebr discarded them."
      ),
      class = "transportebr_error_response",
      call = call
    )
  }
  return(invisible(applied))
}

abort_filter_required <- function(columns, call) {
  example <- c(grep("^int_ano", columns, value = TRUE), columns)[[1]]
  cli::cli_abort(
    c(
      "ONTL requires at least one filter for this dataset.",
      "i" = "Filter by any column, such as {.field {example}}.",
      "i" = "Columns: {.field {columns}}."
    ),
    class = "transportebr_error_filter_required",
    call = call
  )
}

# Column names ---------------------------------------------------------------

#' Drop the type prefix from column names
#'
#' Names that would repeat without the prefix keep it.
#' @noRd
clean_names <- function(names) {
  clean <- sub("^(int|flt|vhr|dte|dtt|tme)_", "", names)
  repeated <- clean %in% clean[duplicated(clean)]
  clean[repeated] <- names[repeated]
  return(clean)
}
