library(httptest2)

# Recorded responses live in tests/testthat/api, saved without the host name
# to keep paths short. data-raw/fixtures.R records them. Inside
# with_mock_api(), a request without a recorded file is an error, so no
# offline test reaches the network.
.mockPaths("api")
set_redactor(function(x) {
  x$url <- sub("ontl-apim.infrasa.gov.br/api/", "", x$url, fixed = TRUE)
  return(x)
})
