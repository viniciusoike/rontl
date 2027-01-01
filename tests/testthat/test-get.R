crashes <- "dprf_acidenterodoviafederal"

# Recorded responses ---------------------------------------------------------

test_that("tbr_get() returns typed rows that match the filters", {
  with_mock_api(
    rows <- tbr_get(crashes, int_ano = 2025, vhr_uf = "AC", max_rows = 3)
  )
  expect_s3_class(rows, "tbl_df")
  expect_equal(dim(rows), c(3, 38))
  expect_identical(rows$int_ano, rep(2025L, 3))
  expect_identical(rows$vhr_uf, rep("AC", 3))
  expect_s3_class(rows$dte_datainversa, "POSIXct")
  expect_type(rows$flt_km, "double")
  expect_identical(rows$int_mes, rep(NA_integer_, 3))
})

test_that("tbr_get() accepts several values for one column", {
  with_mock_api(
    rows <- suppressMessages(
      tbr_get(crashes, int_ano = 2024:2025, vhr_uf = "AC", max_rows = 2)
    )
  )
  expect_equal(nrow(rows), 2)
  expect_true(all(rows$int_ano %in% 2024:2025))
})

test_that("tbr_get() keeps columns and types when nothing matches", {
  with_mock_api(
    rows <- suppressMessages(tbr_get(crashes, int_ano = 1900))
  )
  expect_equal(dim(rows), c(0, 38))
  expect_type(rows$int_ano, "integer")
  expect_type(rows$vhr_uf, "character")
  expect_s3_class(rows$dte_datainversa, "POSIXct")
})

test_that("tbr_get() says when nothing matches", {
  local_fake_server(fake_rows, fake_types)
  expect_message(
    rows <- tbr_get("teste", int_ano = 2025, vhr_uf = "sp"),
    "No rows match.*case-sensitive"
  )
  expect_equal(nrow(rows), 0)
  expect_no_message(tbr_get("teste", int_ano = 2025, vhr_uf = "SP"))
})

test_that("tbr_get() without filters explains that one is needed", {
  with_mock_api({
    cnd <- expect_error(
      tbr_get(crashes),
      class = "transportebr_error_filter_required"
    )
  })
  expect_match(conditionMessage(cnd), "int_ano")
})

# Pages ----------------------------------------------------------------------

test_that("tbr_get() collects every page once, sorted by id", {
  local_fake_server(fake_rows, fake_types)
  rows <- suppressMessages(tbr_get("teste", int_ano = 2024))
  expect_identical(rows$int_idateste, 1:250)
  expect_s3_class(rows$dte_dia, "Date")
})

test_that("tbr_get() sends one paged query for a vector of values", {
  log <- local_fake_server(fake_rows, fake_types)
  rows <- suppressMessages(tbr_get("teste", int_ano = c(2024, 2025, 2025)))
  expect_equal(nrow(rows), 280)
  expect_length(log$queries, 3)
})

test_that("tbr_get() stops at max_rows without fetching extra pages", {
  log <- local_fake_server(fake_rows, fake_types)
  rows <- suppressMessages(tbr_get("teste", int_ano = 2024, max_rows = 150))
  expect_identical(rows$int_idateste, 1:150)
  expect_length(log$queries, 2)
})

test_that("tbr_get() announces the row count of a paged query", {
  local_fake_server(fake_rows, fake_types)
  expect_message(tbr_get("teste", int_ano = 2024), "250")
  expect_no_message(tbr_get("teste", int_ano = 2025))
})

test_that("tbr_get() warns when rows are missing from the pages", {
  local_fake_server(
    fake_rows,
    fake_types,
    after_page = \(rows, page) if (page == 2) rows[-1, ] else rows
  )
  expect_warning(
    suppressMessages(tbr_get("teste", int_ano = 2024)),
    "249",
    class = "transportebr_warning_incomplete"
  )
})

test_that("tbr_get() warns when a single page is short of rows", {
  local_fake_server(
    fake_rows,
    fake_types,
    after_page = \(rows, page) rows[-1, ]
  )
  expect_warning(
    tbr_get("teste", int_ano = 2025),
    "29",
    class = "transportebr_warning_incomplete"
  )
})

test_that("tbr_get() warns when a record has no id", {
  local_fake_server(
    fake_rows,
    fake_types,
    after_page = \(rows, page) {
      if (page == 2) {
        rows$int_idateste[1] <- NA
      }
      rows
    }
  )
  expect_warning(
    rows <- suppressMessages(tbr_get("teste", int_ano = 2024)),
    class = "transportebr_warning_incomplete"
  )
  expect_equal(nrow(rows), 250)
})

test_that("tbr_get() does not sort by a column that is not an id", {
  views <- fake_rows[c("int_ano", "vhr_uf")]
  log <- local_fake_server(views, fake_types[c("int_ano", "vhr_uf")])
  rows <- tbr_get("vw_teste", int_ano = 2025)
  expect_equal(nrow(rows), 30)
  expect_null(log$queries[[1]]$order_by)
})

test_that("tbr_get() warns when a paged dataset has no id to sort by", {
  views <- fake_rows[c("int_ano", "vhr_uf")]
  local_fake_server(views, fake_types[c("int_ano", "vhr_uf")])
  expect_warning(
    suppressMessages(tbr_get("vw_teste", int_ano = 2024)),
    "repeated or missing",
    class = "transportebr_warning_unsorted"
  )
})

test_that("tbr_get() warns when pages overlap", {
  # Page 2 repeats the last row of page 1 and skips its own first row.
  local_fake_server(
    fake_rows,
    fake_types,
    after_page = \(rows, page) {
      if (page == 2) {
        rows$int_idateste[1] <- 100L
      }
      rows
    }
  )
  expect_warning(
    suppressMessages(tbr_get("teste", int_ano = 2024)),
    "repeated",
    class = "transportebr_warning_incomplete"
  )
})

test_that("tbr_get() stops when the server ignores a filter on a later page", {
  local_fake_server(
    fake_rows,
    fake_types,
    applied_on_page = \(applied, page) if (page == 1) applied else list()
  )
  expect_error(
    suppressMessages(tbr_get("teste", int_ano = 2024)),
    "int_ano",
    class = "transportebr_error_response"
  )
})

test_that("tbr_get() stops when the rows lack a declared column", {
  local_fake_server(
    fake_rows,
    fake_types,
    after_page = \(rows, page) rows[names(rows) != "vhr_uf"]
  )
  expect_error(
    tbr_get("teste", int_ano = 2025),
    class = "transportebr_error_response"
  )
})

test_that("tbr_get() names a dataset that has metadata but no rows address", {
  httr2::local_mocked_responses(function(req) {
    if (grepl("/meta$", req$url)) {
      return(httr2::response_json(body = list(types = as.list(fake_types))))
    }
    httr2::response(status_code = 404)
  })
  cnd <- expect_error(
    tbr_get("teste", int_ano = 2025),
    "teste",
    class = "transportebr_error_not_found"
  )
  expect_match(conditionMessage(cnd), "listed in the catalog but unavailable")
})

test_that("a query that is too long says how to split it", {
  httr2::local_mocked_responses(function(req) {
    if (grepl("/meta$", req$url)) {
      return(httr2::response_json(body = list(types = as.list(fake_types))))
    }
    httr2::response(status_code = 414)
  })
  expect_error(
    tbr_get("teste", int_idateste = 1:5000),
    "Split long vectors",
    class = "transportebr_error_http"
  )
})

# Filters --------------------------------------------------------------------

test_that("tbr_get() rejects filters on columns that do not exist", {
  log <- local_fake_server(fake_rows, fake_types)
  cnd <- expect_error(tbr_get("teste", int_anos = 2024), "int_anos")
  expect_match(conditionMessage(cnd), "int_ano,|int_ano\\b")
  expect_length(log$queries, 0)
})

test_that("tbr_get() rejects unnamed and repeated filters", {
  local_fake_server(fake_rows, fake_types)
  expect_error(tbr_get("teste", 2024), "named")
  expect_error(tbr_get("teste", int_ano = 2024, int_ano = 2025), "int_ano")
})

test_that("tbr_get() rejects empty and missing values", {
  # The server would drop such a filter and return every row.
  local_fake_server(fake_rows, fake_types)
  for (bad in list(NA, NULL, integer(), c(2024, NA))) {
    expect_error(tbr_get("teste", int_ano = bad), "int_ano")
  }
  for (bad in list("", "  ", NA_character_)) {
    expect_error(tbr_get("teste", int_ano = 2024, vhr_uf = bad), "vhr_uf")
  }
})

test_that("tbr_get() rejects values of the wrong type", {
  local_fake_server(fake_rows, fake_types)
  expect_error(tbr_get("teste", int_ano = "abc"), "whole number")
  expect_error(tbr_get("teste", int_ano = 2024.5), "whole number")
  expect_error(tbr_get("teste", dte_dia = "01/05/2024"), "date")
  expect_error(tbr_get("teste", dte_dia = "2024-13-01"), "date")
  expect_error(tbr_get("teste", int_ano = "2024.0"), "whole number")
  expect_error(tbr_get("teste", vhr_uf = TRUE), "vhr_uf")
  expect_error(tbr_get("teste", vhr_uf = list("SP")), "vhr_uf")
})

test_that("tbr_get() rejects impossible times", {
  types <- c(
    dtt_hora = "timestamp without time zone",
    tme_hora = "time without time zone"
  )
  bad_stamp <- list(dtt_hora = "2024-05-01 99:99:99")
  expect_error(format_filters(bad_stamp, types), "dtt_hora")
  for (bad in list("nonsense", "25:00:00", "24:00:00.1", "12:60:00", 1230)) {
    expect_error(format_filters(list(tme_hora = bad), types), "tme_hora")
  }
  expect_equal(
    format_filters(list(tme_hora = "12:40:00"), types),
    list(tme_hora = "12:40:00")
  )
})

test_that("tbr_get() writes filter values the way the API expects", {
  types <- c(
    int_cod = "integer",
    flt_km = "double precision",
    vhr_rodovia = "character varying",
    dte_dia = "date",
    dtt_hora = "timestamp without time zone"
  )
  dat <- data.frame(
    int_cod = "100000",
    flt_km = "104.2",
    vhr_rodovia = "116",
    dte_dia = "2024-05-01",
    dtt_hora = "2024-05-01 10:30:00"
  )
  log <- local_fake_server(dat, types)
  # A comma as R's decimal mark must not reach the query.
  withr::local_options(OutDec = ",")
  rows <- tbr_get(
    "teste",
    int_cod = 1e5,
    flt_km = 104.2,
    vhr_rodovia = 116,
    dte_dia = as.Date("2024-05-01"),
    dtt_hora = as.POSIXct("2024-05-01 10:30:00", tz = "America/Sao_Paulo")
  )
  expect_equal(nrow(rows), 1)
  sent <- log$queries[[1]]
  expect_equal(sent$int_cod, "100000")
  expect_equal(sent$flt_km, "104.2")
  expect_equal(sent$vhr_rodovia, "116")
  expect_equal(sent$dte_dia, "2024-05-01")
  expect_equal(sent$dtt_hora, "2024-05-01 10:30:00")
})

test_that("tbr_get() sends numbers and timestamps without losing digits", {
  types <- c(
    int_cod = "bigint",
    flt_lat = "double precision",
    dtt_hora = "timestamp without time zone"
  )
  dat <- data.frame(int_cod = "1", flt_lat = "1", dtt_hora = "1")
  log <- local_fake_server(dat, types)
  sent <- function(...) {
    suppressMessages(tbr_get("teste", ...))
    query <- log$queries[[length(log$queries)]]
    return(query[[...names()]])
  }
  expect_equal(sent(int_cod = "9007199254740993"), "9007199254740993")
  expect_equal(sent(flt_lat = "0.12345678901234567"), "0.12345678901234567")
  third <- 1 / 3
  expect_identical(as.numeric(sent(flt_lat = third)), third)

  stamp <- "2021-03-25 09:05:04.107"
  parsed <- parse_types(data.frame(dtt_hora = stamp), types["dtt_hora"])
  expect_equal(sent(dtt_hora = parsed$dtt_hora), stamp)

  midnight <- as.POSIXct("2021-03-25", tz = "UTC")
  expect_equal(
    sent(dtt_hora = midnight + 1.43e-6),
    "2021-03-25 00:00:00.000001"
  )
  # A fraction that rounds up to a whole second carries over.
  expect_equal(sent(dtt_hora = midnight - 2e-7), "2021-03-25 00:00:00")
})

test_that("tbr_get() accepts filters spliced from a list", {
  local_fake_server(fake_rows, fake_types)
  filters <- list(int_ano = 2025, vhr_uf = factor("SP"))
  rows <- tbr_get("teste", !!!filters)
  expect_equal(nrow(rows), 15)
})

test_that("tbr_get() stops when the server ignores a filter", {
  meta <- list(types = list(int_ano = "integer", vhr_uf = "text"))
  httr2::local_mocked_responses(function(req) {
    if (grepl("/meta$", req$url)) {
      return(httr2::response_json(body = meta))
    }
    body <- list(
      meta = list(
        filters = list(int_ano = "2024"),
        per_page = 1000,
        total = 1
      ),
      data = data.frame(int_ano = 2024, vhr_uf = "MG")
    )
    httr2::response_json(body = body)
  })
  expect_error(
    tbr_get("teste", int_ano = 2024, vhr_uf = "SP"),
    "vhr_uf",
    class = "transportebr_error_response"
  )
})

test_that("tbr_get() checks max_rows and clean", {
  for (bad in list(0, -1, 1.5, NA, "10", c(1, 2))) {
    expect_error(tbr_get("teste", int_ano = 2024, max_rows = bad), "max_rows")
  }
  expect_error(tbr_get("teste", int_ano = 2024, clean = NA), "clean")
})

# Names ----------------------------------------------------------------------

test_that("clean = TRUE drops the type prefixes", {
  local_fake_server(fake_rows, fake_types)
  rows <- tbr_get("teste", int_ano = 2025, clean = TRUE)
  expect_named(rows, c("idateste", "ano", "uf", "dia"))
})

test_that("clean_names() keeps prefixes that tell two columns apart", {
  expect_equal(
    clean_names(c("int_sexo", "vhr_sexo", "flt_km", "tme_hora", "outro")),
    c("int_sexo", "vhr_sexo", "km", "hora", "outro")
  )
  # Stripping one name must not collide with a name that has no prefix.
  expect_equal(clean_names(c("int_ano", "ano")), c("int_ano", "ano"))
})
