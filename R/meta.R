# Metadata -------------------------------------------------------------------

#' Describe the columns of a dataset
#'
#' @param slug Name of the dataset in the API, from the `slug` column of
#'   [tbr_catalog()].
#'
#' @return A tibble with one row per column of the dataset.
#'
#'   - `column`: column name. The prefix hints at the type: `int_` (integer),
#'     `flt_` (number), `vhr_` (text), `dte_` and `dtt_` (date and
#'     timestamp), `tme_` (time).
#'   - `type`: SQL type declared by the API.
#'   - `sample`: value in one example row, as text, or `NA` when that row has
#'     none. It shows how values are written, such as `"MG"` or
#'     `"Minas Gerais"`.
#' @export
#' @examplesIf interactive()
#' tbr_meta("dprf_acidenterodoviafederal")
tbr_meta <- function(slug) {
  check_slug(slug)
  meta <- fetch_meta(slug)
  return(meta)
}

#' Download the metadata of a dataset
#' @noRd
fetch_meta <- function(slug, call = rlang::caller_env()) {
  body <- rlang::try_fetch(
    ontl_request(c("api/public/datasets", slug, "meta"), call = call),
    transportebr_error_not_found = function(cnd) abort_unavailable(slug, call)
  )
  types <- body$types
  ok <- length(types) > 0 &&
    rlang::is_named(types) &&
    all(vapply(types, \(type) rlang::is_string(type) && nzchar(type), NA))
  if (!ok) {
    abort_response(call)
  }
  sample <- vapply(
    names(types),
    \(column) sample_text(body$sample[[column]]),
    character(1),
    USE.NAMES = FALSE
  )
  meta <- tibble::tibble(
    column = names(types),
    type = unlist(types, use.names = FALSE),
    sample = sample
  )
  return(meta)
}

#' A sample value as text, exactly as stored
#' @noRd
sample_text <- function(x) {
  if (is.null(x)) {
    return(NA_character_)
  }
  return(if (is.numeric(x)) number_to_text(x) else as.character(x))
}

#' Report a slug that ONTL does not know
#' @param note An extra line for the message, or `NULL`.
#' @noRd
abort_no_dataset <- function(slug, call, note = NULL) {
  cli::cli_abort(
    c(
      "The ONTL server has no dataset called {.val {slug}}.",
      "i" = "Find the slug of a dataset with {.fun tbr_search}.",
      "i" = note
    ),
    class = "transportebr_error_not_found",
    call = call
  )
}

#' Report a dataset whose address the server does not know
#'
#' The catalog lists some datasets that the server does not provide.
#' @noRd
abort_unavailable <- function(slug, call) {
  abort_no_dataset(
    slug,
    call,
    note = "A dataset can also be listed in the catalog but unavailable from the server."
  )
}
