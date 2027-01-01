# Live tests ask the real API whether it still answers as expected.
#
# They run by default in local test runs, and never on CRAN or offline.
# TRANSPORTEBR_LIVE_TESTS=false turns them off (used by R-CMD-check in CI), and
# TRANSPORTEBR_LIVE_TESTS=true forces them on, so that a scheduled run fails when
# the server is unreachable instead of skipping.
skip_if_not_live <- function() {
  live <- Sys.getenv("TRANSPORTEBR_LIVE_TESTS")
  if (identical(live, "true")) {
    return(invisible(TRUE))
  }
  skip_if(identical(live, "false"), "TRANSPORTEBR_LIVE_TESTS is false")
  skip_on_cran()
  skip_if_offline("ontl-apim.infrasa.gov.br")
}

# A canned HTTP response, for server behaviour that is impractical to record.
local_response <- function(..., env = parent.frame()) {
  response <- httr2::response(...)
  httr2::local_mocked_responses(function(req) response, env = env)
}
