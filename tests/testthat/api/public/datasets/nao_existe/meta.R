httr2::response(
  status_code = 404,
  headers = "Content-Type: application/json",
  body = charToRaw('{"error":"Dataset n\\u00e3o encontrado"}')
)
