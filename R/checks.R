# Argument checks ------------------------------------------------------------

check_string <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!rlang::is_string(x) || is.na(x) || !nzchar(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a single, non-empty string.",
      call = call
    )
  }
  return(invisible(x))
}

#' Slugs become part of the request address, so only plain names are allowed
#' @noRd
check_slug <- function(slug, call = rlang::caller_env()) {
  if (!rlang::is_string(slug) || !grepl("^[A-Za-z0-9_-]+$", slug)) {
    cli::cli_abort(
      c(
        "{.arg slug} must be the name of one dataset, such as {.val antt_pracaspedagio}.",
        "i" = "Find the slug of a dataset with {.fun ontl_search}."
      ),
      call = call
    )
  }
  return(invisible(slug))
}

check_max_rows <- function(
  max_rows,
  arg = rlang::caller_arg(max_rows),
  call = rlang::caller_env()
) {
  ok <- is.numeric(max_rows) &&
    length(max_rows) == 1 &&
    !is.na(max_rows) &&
    max_rows >= 1 &&
    (is.infinite(max_rows) || max_rows == round(max_rows))
  if (!ok) {
    cli::cli_abort(
      "{.arg {arg}} must be a single positive whole number or {.code Inf}.",
      call = call
    )
  }
  return(invisible(max_rows))
}

check_flag <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!rlang::is_bool(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code TRUE} or {.code FALSE}.",
      call = call
    )
  }
  return(invisible(x))
}

check_regex <- function(pattern, call = rlang::caller_env()) {
  valid <- tryCatch(
    {
      suppressWarnings(grepl(pattern, ""))
      TRUE
    },
    error = function(cnd) FALSE
  )
  if (!valid) {
    cli::cli_abort(
      "{.arg pattern} is not a valid regular expression: {.val {pattern}}.",
      call = call
    )
  }
  return(invisible(pattern))
}
