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
