# Bulk files -----------------------------------------------------------------

#' Download the full-history file of a dataset
#'
#' Some datasets have a bulk file with every record, listed in the
#' `bulk_file` column of [tbr_catalog()]. `tbr_download()` saves the file to
#' disk, and [tbr_read_bulk()] reads it.
#'
#' Files range from 1 MB to 7 GB. By default they are cached in
#' `tools::R_user_dir("transportebr", "cache")`. Set
#' `options(transportebr.cache_dir = "<folder>")` to use another folder, such
#' as an external drive. To free the space, delete the file.
#'
#' ONTL updates these files in place. A cached file stays as it was
#' downloaded until you ask for a new one with `overwrite = TRUE`.
#'
#' @inheritParams tbr_meta
#' @param dir Folder where the file is saved, created if needed. `NULL` means
#'   the cache folder.
#' @param overwrite If `TRUE`, download the file again even when `dir`
#'   already has it.
#'
#' @return The path to the file, named after the dataset, with extension
#'   `.csv` or `.zip`.
#' @export
#' @examplesIf interactive()
#' path <- tbr_download("antaq_cargaconteinerizada")
#' tbr_read_bulk(path)
tbr_download <- function(slug, dir = NULL, overwrite = FALSE) {
  check_slug(slug)
  check_flag(overwrite)
  if (is.null(dir)) {
    dir <- getOption(
      "transportebr.cache_dir",
      tools::R_user_dir("transportebr", "cache")
    )
  }
  check_string(dir)

  cached <- file.path(dir, paste0(slug, c(".csv", ".zip")))
  cached <- cached[file.exists(cached) & !dir.exists(cached)]
  cached <- cached[order(file.mtime(cached), decreasing = TRUE)]
  if (length(cached) > 0 && !overwrite) {
    saved_on <- format(file.mtime(cached[[1]]), "%Y-%m-%d")
    cli::cli_inform(c(
      "i" = "Using the file saved on {saved_on}. Set {.code overwrite = TRUE} to download it again."
    ))
    return(cached[[1]])
  }

  bulk_file <- find_bulk_file(slug)
  path <- file.path(dir, paste0(slug, ".", tools::file_ext(bulk_file)))
  download_bulk(bulk_file, path)
  # ONTL may switch between CSV and ZIP, which leaves an old file behind.
  old <- setdiff(cached, path)
  kept <- old[!remove_files(old)]
  if (length(kept) > 0) {
    cli::cli_warn(
      c(
        "Could not delete the old file {.path {kept}}.",
        "i" = "Delete it yourself, or a later call may use it instead of the new one."
      ),
      class = "transportebr_warning_old_file"
    )
  }
  return(path)
}

#' Delete files, and return whether each one was deleted
#'
#' On its own so that tests can stand in for a file that cannot be deleted.
#' @noRd
remove_files <- function(paths) {
  return(suppressWarnings(file.remove(paths)))
}

#' Look up the bulk file of a dataset in the catalog
#' @noRd
find_bulk_file <- function(slug, call = rlang::caller_env()) {
  catalog <- fetch_catalog(call)
  bulk_file <- catalog$bulk_file[catalog$slug == slug]
  if (length(bulk_file) == 0) {
    abort_no_dataset(slug, call)
  }
  # A dataset can sit in more than one folder.
  bulk_file <- bulk_file[!is.na(bulk_file)]
  if (length(bulk_file) == 0) {
    cli::cli_abort(
      c(
        "ONTL publishes no bulk file for {.val {slug}}.",
        "i" = "Use {.fun tbr_get} to download its rows."
      ),
      class = "transportebr_error_no_bulk_file",
      call = call
    )
  }
  if (!grepl("^[A-Za-z0-9_-]+[.](csv|zip)$", bulk_file[[1]])) {
    abort_response(call)
  }
  return(bulk_file[[1]])
}

#' Download a bulk file
#'
#' Writes to a partial file in the same folder and renames it when done, so
#' an interrupted download never looks like a finished one.
#' @noRd
download_bulk <- function(bulk_file, path, call = rlang::caller_env()) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  part <- tempfile(paste0(basename(path), "-"), dirname(path), ".part")
  on.exit(unlink(part))

  # Large files take long, so there is no limit on the total time, only on
  # how long the transfer can stall.
  req <- build_request(c("repositorio/apim", bulk_file), list(), call) |>
    httr2::req_options(
      timeout_ms = 0,
      connecttimeout = 30,
      low_speed_limit = 1,
      low_speed_time = 60
    ) |>
    httr2::req_progress()

  cli::cli_inform(c("i" = "Downloading {.file {bulk_file}} from ONTL."))
  resp <- with_connection_error(perform_to_file(req, part), call)
  check_status(resp, call)
  if (!is_complete_file(resp, part, bulk_file)) {
    abort_response(call)
  }

  moved <- suppressWarnings(file.rename(part, path))
  if (!moved) {
    cli::cli_abort("Could not save {.path {path}}.", call = call)
  }
  return(invisible(path))
}

#' Did the server send a whole file of the expected kind?
#'
#' curl already fails when a transfer ends before the announced size.
#' @noRd
is_complete_file <- function(resp, path, bulk_file) {
  is_full <- httr2::resp_status(resp) == 200 && file.size(path) > 0
  is_page <- identical(httr2::resp_content_type(resp), "text/html")
  if (!is_full || is_page) {
    return(FALSE)
  }
  return(tools::file_ext(bulk_file) != "zip" || is_zip(path))
}

#' Does a file open as a ZIP archive?
#'
#' The list of members sits at the end, so this also catches cut-off files.
#' @noRd
is_zip <- function(path) {
  members <- tryCatch(
    suppressWarnings(utils::unzip(path, list = TRUE)),
    error = function(cnd) NULL
  )
  return(!is.null(members) && nrow(members) > 0)
}

#' Thin wrapper, so that tests can replace the transfer
#' @noRd
perform_to_file <- function(req, path) {
  return(httr2::req_perform(req, path = path))
}

# Reader ---------------------------------------------------------------------

#' Read a bulk file
#'
#' Reads a file saved by [tbr_download()]. Bulk files are
#' semicolon-separated and encoded in Windows-1252, and their column names
#' differ from the ones [tbr_meta()] lists.
#'
#' The decimal mark varies between files, so transportebr detects it for each
#' column. A column stays as text when the detection is not safe, for example
#' when it mixes commas and points, holds codes with leading zeros, or could
#' be using thousands separators (`"1.234"` and nothing clearer). Dates also
#' stay as text, because each file writes them in its own format.
#'
#' The whole file is read into memory. Use `n_max` to look at the first rows
#' of a large one.
#'
#' @param path Path to a `.csv` file, or to a `.zip` file with one CSV.
#' @param n_max Maximum number of rows to read.
#'
#' @return A tibble with one row per record. If readr warns about malformed
#'   lines, `readr::problems()` lists them.
#' @export
#' @examplesIf interactive()
#' path <- tbr_download("antaq_cargaconteinerizada")
#' tbr_read_bulk(path, n_max = 100)
tbr_read_bulk <- function(path, n_max = Inf) {
  check_string(path)
  if (!file.exists(path)) {
    cli::cli_abort("{.arg path} must be an existing file, not {.path {path}}.")
  }
  check_max_rows(n_max)
  rlang::check_installed("readr", "to read bulk files.")

  dat <- readr::read_delim(
    path,
    delim = ";",
    locale = readr::locale(encoding = "windows-1252"),
    col_types = readr::cols(.default = readr::col_character()),
    na = "",
    trim_ws = TRUE,
    n_max = n_max
  )
  columns <- lapply(dat, parse_text_number)
  names(columns) <- trimws(names(dat))
  rows <- tibble::new_tibble(columns, nrow = nrow(dat))
  if (nrow(readr::problems(dat)) > 0) {
    attr(rows, "problems") <- attr(dat, "problems")
  }
  return(rows)
}

#' Convert text to numbers when every value is one
#'
#' Accepts plain digits with either a comma or a point as the decimal mark,
#' the same one in the whole column. The column stays as text when a value
#' may not be a number (codes with leading zeros), may use thousands
#' separators, or does not fit in a double.
#' @noRd
parse_text_number <- function(x) {
  values <- unique(x[!is.na(x)])
  digits <- "^-?(0|[1-9][0-9]*)"
  with_comma <- all(grepl(paste0(digits, "(,[0-9]+)?$"), values))
  with_point <- all(
    grepl(paste0(digits, "([.][0-9]+)?(E-?[0-9]+)?$"), values)
  )
  if (length(values) == 0 || !(with_comma || with_point)) {
    return(x)
  }

  # "1.234" alone can be 1.234 or 1,234. Any other shape settles it.
  decimals <- values[!grepl("^-?[0-9]+$", values)]
  ambiguous <- length(decimals) > 0 &&
    all(grepl("^-?[1-9][0-9]{0,2}[.,][0-9]{3}$", decimals))
  too_long <- any(nchar(sub("^-?([0-9]+).*$", "\\1", values)) > 15)
  numbers <- as.numeric(sub(",", ".", values, fixed = TRUE))
  is_zero <- grepl("^-?0([.,]0+)?(E-?[0-9]+)?$", values)
  out_of_range <- any(is.infinite(numbers) | (numbers == 0 & !is_zero))
  if (ambiguous || too_long || out_of_range) {
    return(x)
  }
  return(as.numeric(sub(",", ".", x, fixed = TRUE)))
}
