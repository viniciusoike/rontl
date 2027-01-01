# transportebr plan

transportebr wraps the data API of the National Transport and Logistics
Observatory (ONTL), run by Infra S.A. Users browse the catalog, check a dataset's
schema, and fetch rows filtered on the server, so a query for one highway or
one year no longer needs a 600 MB download. Bulk files stay available for
full-history work.

## What the API exposes

The API has no public documentation. The endpoints below come from the
network traffic of <https://ontl-apim.infrasa.gov.br/>, observed on
2026-11-18. The claims in this section were checked against live responses
on 2026-12-25.

| Purpose | Request | Returns |
|---|---|---|
| Catalog | `GET /api/gerencial/tree` | Folder tree as JSON |
| Dataset page | `GET /api/gerencial/datasets/<id>` | Metadata behind one catalog entry |
| Schema | `GET /api/public/datasets/<slug>/meta` | `schema`, `table`, `columns`, `types` (SQL types), `sample` (one row), `filterableColumns`, `source_type` |
| Rows | `GET /api/public/datasets/<slug>?<col>=<value>&page=<n>&per_page=<n>` | `{meta, data}` |
| Bulk file | `GET /repositorio/apim/<downloads_link>` | CSV or ZIP |

Base URL: `https://ontl-apim.infrasa.gov.br`.

### Catalog

The tree is a list of nine top-level folders. Each node has `id`, `type`
(`folder` or `dataset`), `name`, `slug`, `order`, `parent_id` and
`children`. Dataset nodes carry a `dataset` object with `visibility`,
`description_title`, `description`, `dashboard_link`, `api_link` and
`downloads_link`.

The tree held 293 dataset nodes in December 2026. Every node had an
`api_link`, which is the slug that the data endpoints accept. The node's own
`slug` is null for 12 datasets, so the package uses `api_link`. One dataset
(`antt_valepedagioobrigatorio`) sits in two folders. Fifteen datasets had a
`downloads_link`, such as `128.csv` (PRF crashes) or `127.zip` (PRF
victims). The largest folders are the statistical yearbook (`ANUÁRIO`) and
socioeconomic indicators. Yearbook datasets are database views.

On 2027-01-01 the server answered HTTP 404 for two listed datasets,
`abcr_trafegopedagiado` and `abcr_tarifaspedagio`. The metadata of the
others was available.

### Rows

- Any column works as an equality filter: `?int_ano=2025&vhr_uf=MG`.
  Filters on different columns combine with AND. Matching is case-sensitive.
- A repeated array parameter matches any of its values:
  `?int_ano[]=2024&int_ano[]=2025` returns both years in one paged query. A
  comma-separated value fails with HTTP 500.
- The server ignores unknown columns and empty values without an error, so a
  typo returns more rows than intended. `meta$filters` echoes the filters
  the server applied.
- A value of the wrong type (`int_ano=abc`) fails with HTTP 500 and an HTML
  page.
- Requests without a filter fail with HTTP 400, `"Pelo menos um filtro é
  obrigatório para este dataset"`. Every dataset tested has this rule,
  including views without a date column.
- `per_page` is capped at 1,000; larger values fall back to 1,000. `meta`
  reports `total`, `count`, `page` and `per_page`, so the page count is
  known after the first request.
- Rows come in no guaranteed order by default. `order_by=<column>` and
  `order_dir=asc|desc` (default `desc`) sort by one column. Lists of columns
  and unknown columns are echoed in `meta` and otherwise ignored.
- Column selection does not work: `columns`, `fields` and `select` are
  ignored.
- No range filters were found. `int_ano[gte]=2024` and
  `int_ano[min]=2024` are read as plain lists of values.
- Responses carry `X-RateLimit-Limit: 60`. The window looks like one minute,
  the default of the Laravel framework that serves the API; it was not
  tested by exceeding it.
- One page of 1,000 rows took 0.6 to 1.7 s. A year of PRF crashes (about
  72,000 rows) needs 73 requests, or about 90 s under the rate limit.

### Columns

Names carry a type prefix: `int_` (integer), `flt_` (numeric), `vhr_`
(character), `dte_`/`dtt_` (date and timestamp), `tme_` (time). The prefix
does not always match the SQL type: `dte_datainversa` is a timestamp, and
some `int_` columns are `numeric`. Types therefore come from `meta`. The
API sends `numeric` values as JSON strings.

Tables start with an integer id column (`int_ida...`) and carry ETL
bookkeeping columns (`dtt_etlultimaalteracao`, `dtt_etlcarga`,
`vhr_etlname`). Views have neither.

### Bulk files

Bulk CSVs are semicolon-delimited and encoded in Windows-1252 (a superset of
Latin-1; some files contain its en dash), with Portuguese headers that
differ from the API column names. Each ZIP holds one CSV. Sizes range from
1 MB (`295.zip`, containerized cargo) to 7 GB (`044.csv`, vehicle fleet).

Formats vary by file. The decimal mark is a comma in most files and a point
in `128.csv`. Dates appear as `01/01/2010`, `2004/05/09 00:00:00.000` and,
in the PRF crash file (`128.csv`), as Java timestamps (`Sat Mar 03 00:00:00
BRT 2012`). That file also has latitude and longitude on inconsistent
scales. Some files pad text with trailing spaces.

## Scope of version 0.1.0

| Function | Job |
|---|---|
| `tbr_catalog()` | Flatten the tree into a tibble: id, slug, name, folder path, description, dashboard link, bulk file |
| `tbr_search(pattern)` | Filter the catalog by name, description or slug |
| `tbr_meta(slug)` | Columns and types of one dataset |
| `tbr_get(slug, ..., max_rows = Inf)` | Filters from `...`, pages through results, returns a typed tibble |
| `tbr_download(slug, dir)` | Fetch the bulk file, with caching, and return its path |
| `tbr_read_bulk(path)` | Read a downloaded CSV or ZIP into a tibble |

Internal helpers:

- `ontl_request()`: one place for the base URL, user agent, retries,
  throttling and error translation.
- `parse_types()`: convert columns from the `meta` types.
- `clean_names()`: optional removal of type prefixes (`int_ano` becomes
  `ano`), switched on with `clean = TRUE`.

## Design decisions

- **httr2.** `req_retry()` handles transient failures, and
  `req_throttle()` keeps the client under the server's limit of 60 requests
  per minute. Default throttle: 50 requests per minute, adjustable with an
  option. Pages are requested in a plain loop, which parses each page as it
  arrives instead of holding every response in memory.
- **Vector filters.** `tbr_get("dprf_acidenterodoviafederal", int_ano =
  2023:2025)` sends one query with an array parameter. This works around the
  missing range filters.
- **Checked filters.** The server ignores what it does not understand, so
  the client rejects unknown columns, missing values and values of the wrong
  type, and compares the filters echoed in `meta` with the ones it sent.
- **Stable pages.** Queries sort by the id column when the dataset has one,
  and warn when the number of rows received differs from `total`.
- **Clear errors.** Translate the API's Portuguese error messages into cli
  errors that say a filter is missing and list the dataset's columns.
- **Progress.** A cli progress bar when a query spans more than a few
  pages, and a message with the total row count before fetching.
- **Caching.** Bulk downloads go to `tools::R_user_dir("transportebr", "cache")`
  by default; the user can pass another `dir`. Skip a file if it is
  already there, unless `overwrite = TRUE`. Responses from the API are not
  cached in version 0.1.0.
- **Encoding.** API JSON is UTF-8. Bulk CSVs are read with
  `locale(encoding = "windows-1252")`.
- **Bulk types.** The reader detects the decimal mark column by column.
  Dates and ambiguous columns stay as text, because formats vary across
  files.
- **Name and prefix.** The package was called rontl until the first release.
  ONTL already gathers the data of the federal agencies, so functions share
  the package prefix `tbr_` instead of naming the source. CRAN has an
  unrelated client for the same API, ontlr. Internal names that refer to the
  server keep `ontl_`.
- **Dependencies.** Imports: cli, httr2, jsonlite, rlang, tibble. readr is
  suggested, only for the bulk reader. Avoid dplyr in the package.

## Testing

Write tests first.

1. Record fixtures with httptest2 for the catalog, one `meta`, one page of
   rows, the HTTP 400 "filter required" response and an empty result.
2. Unit tests run offline against the fixtures: catalog flattening, type
   parsing, name cleaning, page arithmetic, vector filter expansion, error
   translation.
3. A small set of live tests, skipped on CRAN and when offline
   (`skip_on_cran()`, `skip_if_offline()`), checks that the endpoints still
   answer with the expected shape. These tests warn early if the
   undocumented API changes. `TRANSPORTEBR_LIVE_TESTS=false` turns them off in
   R-CMD-check, and `TRANSPORTEBR_LIVE_TESTS=true` makes the weekly run fail,
   instead of skipping, when the server is unreachable.

## Milestones

1. `ontl_request()` and `tbr_catalog()`, with fixtures and tests.
2. `tbr_meta()` and type parsing.
3. `tbr_get()`: filters, pagination, vector filters, progress, errors.
4. `tbr_download()` with caching and the Windows-1252 reader.
5. README with a worked example (PRF crashes on one highway), a vignette,
   and the pkgdown site.
6. GitHub Actions: R-CMD-check on macOS, Windows and Linux, and a weekly
   run of the live tests.

## Risks and open questions

- **The API may change.** It is internal to the ONTL site. Email
  ontl@infrasa.gov.br to ask whether the public endpoints are meant to be
  stable and to confirm the rate limit.
- **Whole tables need a filter.** The server refuses unfiltered queries,
  even for small tables. Users can filter on every year (`int_ano =
  2010:2025`).
- **Views have no id.** Paging through a view with more than 1,000 rows has
  no guaranteed order, so `tbr_get()` warns when that happens. The views
  tested were far smaller.
- **Full-history queries are slow.** All PRF crashes take about 2,250
  requests, or 45 minutes under the rate limit. Point users to `tbr_download()` in the docs and in a message
  when `total` is large.
