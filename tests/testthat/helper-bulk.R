# Write lines the way ONTL ships bulk files: Windows-1252, semicolons, CRLF.
write_bulk_csv <- function(lines, path) {
  raw <- iconv(enc2utf8(lines), "UTF-8", "windows-1252", toRaw = TRUE)
  crlf <- as.raw(c(0x0d, 0x0a))
  writeBin(unlist(lapply(raw, \(line) c(line, crlf))), path)
  return(invisible(path))
}

# Rows of 128.csv (PRF crashes), with a subset of its columns.
bulk_crashes <- c(
  "ID acidentes em rodovias federais;Data inversa;Ano;Dia da semana;UF;Rodovia;KM;Nome do munic\u00edpio",
  "1069183;Sat Mar 03 00:00:00 BRT 2012;2012;S\u00e1bado;SI;-1;0.0;",
  "238324;Fri Jun 08 00:00:00 BRT 2007;2007;Sexta-Feira;SP;116;104.2;S\u00e3o Paulo"
)

# Answer the catalog request from the fixture and the file request with
# `body`. Returns a log with the addresses of the files requested.
local_bulk_server <- function(
  body = "a;b\r\n1;2\r\n",
  status = 200,
  type = "text/csv",
  bulk_file = "128.csv",
  env = parent.frame()
) {
  log <- new.env()
  log$urls <- character()
  tree <- readLines(test_path("api", "gerencial", "tree.json"))
  catalog <- charToRaw(paste(
    sub("128.csv", bulk_file, tree, fixed = TRUE),
    collapse = "\n"
  ))
  httr2::local_mocked_responses(
    function(req) {
      httr2::response(
        headers = "Content-Type: application/json",
        body = catalog
      )
    },
    env = env
  )
  # httr2 does not write mocked responses to disk, so the step that does is
  # replaced here.
  testthat::local_mocked_bindings(
    perform_to_file = function(req, path) {
      log$urls <- c(log$urls, req$url)
      writeBin(charToRaw(body), path)
      httr2::response(
        status_code = status,
        headers = paste("Content-Type:", type),
        body = charToRaw(body)
      )
    },
    .package = "transportebr",
    .env = env
  )
  return(log)
}
