# Records the API responses used by the offline tests.
#
# Run from the package root to refresh the fixtures. Each file is saved where
# httptest2 looks for it, with the host left out to keep paths short. The
# catalog is trimmed to a few nodes; the other responses are stored as sent.

library(httptest2)

fixture_dir <- here::here("tests", "testthat", "api")
base_url <- "https://ontl-apim.infrasa.gov.br/api/"

record <- function(path) {
  resp <- httr2::request(paste0(base_url, path)) |>
    httr2::req_user_agent("R data client (httr2)") |>
    httr2::req_error(is_error = \(resp) FALSE) |>
    httr2::req_perform()
  Sys.sleep(1.2)

  mock <- build_mock_url(httr2::request(paste0("https://", path)))
  file <- file.path(fixture_dir, mock)
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  body <- httr2::resp_body_string(resp)

  if (httr2::resp_status(resp) == 200) {
    writeLines(body, paste0(file, ".json"), useBytes = TRUE)
    return(invisible(paste0(file, ".json")))
  }
  # httptest2 reads non-200 responses from .R files.
  code <- c(
    "httr2::response(",
    sprintf("  status_code = %d,", httr2::resp_status(resp)),
    '  headers = "Content-Type: application/json",',
    sprintf("  body = charToRaw(%s)", encodeString(body, quote = "'")),
    ")"
  )
  writeLines(code, paste0(file, ".R"), useBytes = TRUE)
  return(invisible(paste0(file, ".R")))
}

# Catalog -----------------------------------------------------------------

# Toll plazas and toll concessions, PRF crashes (with a bulk file), two
# datasets with a null slug, and the empty folder "Nova pasta".
keep_ids <- c(818, 819, 905, 1161, 1166)

trim_tree <- function(nodes) {
  kept <- lapply(nodes, function(node) {
    if (node$type == "dataset") {
      return(if (node$id %in% keep_ids) node)
    }
    was_empty <- length(node$children) == 0
    node$children <- trim_tree(node$children)
    return(if (was_empty || length(node$children) > 0) node)
  })
  return(Filter(Negate(is.null), kept))
}

tree_file <- record("gerencial/tree")
tree <- jsonlite::read_json(tree_file)
jsonlite::write_json(
  trim_tree(tree),
  tree_file,
  auto_unbox = TRUE,
  null = "null",
  pretty = TRUE
)

# Metadata ----------------------------------------------------------------

record("public/datasets/dprf_acidenterodoviafederal/meta")
record("public/datasets/dprf_vitimasemacidentesrodoviasfederais/meta")
record("public/datasets/cenipa_acidenteporocoreaeronave/meta")
record("public/datasets/nao_existe/meta")

# Rows --------------------------------------------------------------------

crashes <- "public/datasets/dprf_acidenterodoviafederal"
by_id <- "order_by=int_idaacidenterodoviafederal&order_dir=asc"

record(paste0(
  crashes,
  "?int_ano=2025&vhr_uf=AC&",
  by_id,
  "&per_page=3&page=1"
))
record(paste0(
  crashes,
  "?int_ano%5B%5D=2024&int_ano%5B%5D=2025&vhr_uf=AC&",
  by_id,
  "&per_page=2&page=1"
))
record(paste0(crashes, "?int_ano=1900&", by_id, "&per_page=1000&page=1"))
record(paste0(crashes, "?", by_id, "&per_page=1000&page=1"))
