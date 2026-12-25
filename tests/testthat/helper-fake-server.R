# A stand-in for the rows endpoint, for behaviour that spans many pages.
#
# It follows the real API: filters match any of the values sent, unknown
# columns are ignored, `per_page` is capped, and rows only come in a stable
# order when sorted by a column. Requests are kept in `log`.
local_fake_server <- function(
  dat,
  types,
  cap = 100,
  source_type = "table",
  after_page = NULL,
  applied_on_page = NULL,
  env = parent.frame()
) {
  log <- new.env()
  log$queries <- list()

  answer <- function(req) {
    url <- httr2::url_parse(req$url)
    if (endsWith(url$path, "/meta")) {
      body <- list(
        columns = names(types),
        types = as.list(types),
        sample = as.list(dat[1, ]),
        source_type = source_type
      )
      return(httr2::response_json(body = body))
    }
    query <- url$query
    log$queries <- c(log$queries, list(query))

    names(query) <- sub("[]", "", names(query), fixed = TRUE)
    applied <- split(unlist(query), names(query))
    applied <- applied[names(applied) %in% names(dat)]
    if (length(applied) == 0) {
      body <- list(error = "Pelo menos um filtro \u00e9 obrigat\u00f3rio")
      return(httr2::response_json(status_code = 400, body = body))
    }
    keep <- rep(TRUE, nrow(dat))
    for (column in names(applied)) {
      keep <- keep & as.character(dat[[column]]) %in% applied[[column]]
    }
    rows <- dat[keep, , drop = FALSE]
    if (is.null(query$order_by)) {
      rows <- rows[sample(nrow(rows)), , drop = FALSE]
    } else {
      rows <- rows[order(rows[[query$order_by]]), , drop = FALSE]
    }

    per_page <- min(as.integer(query$per_page), cap)
    page <- as.integer(query$page)
    index <- seq_len(nrow(rows))
    on_page <- rows[ceiling(index / per_page) == page, , drop = FALSE]
    if (!is.null(after_page)) {
      on_page <- after_page(on_page, page)
    }
    if (!is.null(applied_on_page)) {
      applied <- applied_on_page(applied, page)
    }
    body <- list(
      meta = list(
        filters = lapply(applied, \(x) if (length(x) == 1) x[[1]] else x),
        page = page,
        per_page = per_page,
        total = nrow(rows),
        count = nrow(on_page)
      ),
      data = on_page
    )
    return(httr2::response_json(body = body))
  }
  httr2::local_mocked_responses(answer, env = env)
  return(log)
}

# 250 rows in 2024 and 30 in 2025, stored out of order.
fake_rows <- data.frame(
  int_idateste = 280:1,
  int_ano = rep(c(2025L, 2024L), c(30, 250)),
  vhr_uf = rep(c("SP", "MG"), 140),
  dte_dia = "2024-05-01"
)
fake_types <- c(
  int_idateste = "integer",
  int_ano = "integer",
  vhr_uf = "character varying",
  dte_dia = "date"
)
