httr2::response(
  status_code = 400,
  headers = "Content-Type: application/json",
  body = charToRaw(
    '{"error":"Pelo menos um filtro \\u00e9 obrigat\\u00f3rio para este dataset","message":"Esta tabela possui coluna temporal; informe algum par\\u00e2metro de filtro."}'
  )
)
