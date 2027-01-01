test_that("a missing resource gives a classed error", {
  local_response(
    status_code = 404,
    headers = "Content-Type: application/json",
    body = charToRaw('{"error":"Dataset n\\u00e3o encontrado"}')
  )
  expect_error(tbr_catalog(), class = "transportebr_error_not_found")
})

test_that("a server error shows the status and no HTML", {
  local_response(
    status_code = 500,
    headers = "Content-Type: text/html",
    body = charToRaw("<!DOCTYPE html><html>Server Error</html>")
  )
  cnd <- expect_error(tbr_catalog(), class = "transportebr_error_http")
  expect_match(conditionMessage(cnd), "500")
  expect_no_match(conditionMessage(cnd), "DOCTYPE")
})

test_that("other errors keep the message sent by the server", {
  local_response(
    status_code = 422,
    headers = "Content-Type: application/json",
    body = charToRaw('{"error":"Mensagem {do} servidor"}')
  )
  expect_error(
    tbr_catalog(),
    "Mensagem {do} servidor",
    fixed = TRUE,
    class = "transportebr_error_http"
  )
})

test_that("exceeding the rate limit points to the option", {
  local_response(status_code = 429)
  expect_error(
    tbr_catalog(),
    "transportebr.requests_per_minute",
    class = "transportebr_error_rate_limit"
  )
})

test_that("a page that is not JSON gives a classed error", {
  local_response(
    status_code = 200,
    headers = "Content-Type: text/html",
    body = charToRaw("<html>Em manuten\u00e7\u00e3o</html>")
  )
  expect_error(tbr_catalog(), class = "transportebr_error_response")
})

test_that("a connection failure gives a classed error", {
  httr2::local_mocked_responses(function(req) {
    rlang::abort("Could not resolve host", class = "httr2_failure")
  })
  expect_error(tbr_catalog(), class = "transportebr_error_connection")
})

test_that("requests go to the ONTL host with a generic user agent", {
  sent <- NULL
  httr2::local_mocked_responses(function(req) {
    sent <<- req
    httr2::response_json(body = list())
  })
  tbr_catalog()
  expect_equal(
    sent$url,
    "https://ontl-apim.infrasa.gov.br/api/gerencial/tree"
  )
  expect_no_match(sent$options$useragent, "@|github|vinicius")
})

test_that("the throttle option must be a positive number", {
  local_response(status_code = 200)
  for (bad in list(0, -1, NA, "fast", c(1, 2))) {
    withr::local_options(transportebr.requests_per_minute = bad)
    expect_error(tbr_catalog(), "transportebr.requests_per_minute")
  }
})

test_that("retries keep the pace set for requests", {
  busy <- function(...) httr2::response(status_code = 503, headers = list(...))
  # The server's delay counts only when it is the longer one.
  expect_equal(retry_delay(busy(`Retry-After` = "0"), pace = 1.2), 1.2)
  expect_equal(retry_delay(busy(`Retry-After` = "30"), pace = 1.2), 30)
  # NA hands the decision to the backoff, which also respects the pace.
  expect_true(is.na(retry_delay(busy(), pace = 1.2)))
  expect_gte(min(replicate(50, retry_backoff(1, pace = 10))), 10)
})
