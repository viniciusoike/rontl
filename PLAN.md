# rontl plan

rontl wraps the data API of the National Transport and Logistics Observatory
(ONTL), run by Infra S.A. Users browse the catalog, check a dataset's
schema, and fetch rows filtered on the server, so a query for one highway or
one year no longer needs a 600 MB download. Bulk files stay available for
full-history work.

## What the API exposes

The API has no public documentation. The endpoints below come from the
network traffic of <https://ontl-apim.infrasa.gov.br/>, observed on
2026-11-18.

| Purpose | Request | Returns |
|---|---|---|
| Catalog | `GET /api/gerencial/tree` | Folder tree as JSON |
| Dataset page | `GET /api/gerencial/datasets/<id>` | Metadata behind one catalog entry |
| Schema | `GET /api/public/datasets/<slug>/meta` | `schema`, `table`, `columns`, `types` (SQL types) |
| Rows | `GET /api/public/datasets/<slug>?<col>=<value>&page=<n>&per_page=<n>` | `{meta, data}` |
| Bulk file | `GET /repositorio/apim/<downloads_link>` | CSV or ZIP |

Base URL: `https://ontl-apim.infrasa.gov.br`.

### Catalog

The tree is a list of nine top-level folders. Each node has `id`, `type`
(`folder` or `dataset`), `name`, `slug`, `order`, `parent_id` and
`children`. Dataset nodes carry a `dataset` object with `visibility`,
`description_title`, `description`, `dashboard_link`, `api_link` and
`downloads_link`.

The tree held 293 datasets in November 2026. Every dataset had an
`api_link` (equal to its slug), and 15 had a `downloads_link`, such as
`128.csv` (PRF crashes) or `127.zip` (PRF victims). The largest folders are
the statistical yearbook (`ANUÁRIO`) and socioeconomic indicators.

### Rows

- Any column works as an equality filter: `?int_ano=2025&vhr_uf=MG`.
  Repeated filters combine with AND.
- Datasets with a date column reject requests without a filter: HTTP 400,
  `"Pelo menos um filtro é obrigatório para este dataset"`.
- `per_page` is capped at 1,000; larger values fall back to 1,000. `meta`
  reports `total`, `count`, `page` and `per_page`, so the page count is
  known after the first request.
- One page of 1,000 rows took about 0.6 s. A year of PRF crashes (about
  72,000 rows) needs 73 requests.
- `meta` also returns `order_by`, `order_dir`, `has_temporal` and
  `source_type`. Ordering parameters have not been tested.
- No range filters were found. A span of years means one query per year.

### Columns

Names carry a type prefix: `int_` (integer), `flt_` (numeric), `vhr_`
(character), `dte_`/`dtt_` (date and timestamp). ETL bookkeeping columns
(`dtt_etlultimaalteracao`, `dtt_etlcarga`, `vhr_etlname`) appear in every
table.

### Bulk files

Bulk CSVs are semicolon-delimited and Latin-1 encoded, with Portuguese
headers that differ from the API column names. The PRF crash file
(`128.csv`) stores dates as Java timestamps (`Sat Mar 03 00:00:00 BRT
2012`) and has latitude and longitude on inconsistent scales.

## Scope of version 0.1.0

| Function | Job |
|---|---|
| `ontl_catalog()` | Flatten the tree into a tibble: id, slug, name, folder path, description, dashboard link, bulk file |
| `ontl_search(pattern)` | Filter the catalog by name or description |
| `ontl_meta(slug)` | Columns and types of one dataset |
| `ontl_get(slug, ..., max_rows = Inf)` | Filters from `...`, pages through results, returns a typed tibble |
| `ontl_download(slug, dir)` | Fetch the bulk file, with caching |

Internal helpers:

- `ontl_request()`: one place for the base URL, user agent, retries,
  throttling and error translation.
- `parse_types()`: convert columns from the `meta` types.
- `clean_names()`: optional removal of type prefixes (`int_ano` becomes
  `ano`), switched on with `clean = TRUE`.

## Design decisions

- **httr2.** `req_perform_iterative()` handles pagination,
  `req_retry()` handles transient failures, and `req_throttle()` keeps the
  client polite. Default throttle: a few requests per second, adjustable
  with an option.
- **Vector filters.** `ontl_get("dprf_acidenterodoviafederal", int_ano =
  2023:2025)` expands into one query per value and binds the results. This
  works around the missing range filters.
- **Clear errors.** Translate the API's Portuguese error messages into cli
  errors that name the missing filter and list the dataset's date columns.
- **Progress.** A cli progress bar when a query spans more than a few
  pages, and a message with the total row count before fetching.
- **Caching.** Bulk downloads go to `tools::R_user_dir("rontl", "cache")`
  by default; the user can pass another `dir`. Skip a file if it is
  already there, unless `overwrite = TRUE`. Responses from the API are not
  cached in version 0.1.0.
- **Encoding.** API JSON is UTF-8. Bulk CSVs are read with
  `locale(encoding = "latin1")`.
- **Dependencies.** Imports: cli, httr2, rlang, tibble. Add readr only for
  the bulk reader. Avoid dplyr in the package.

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
   undocumented API changes.

## Milestones

1. `ontl_request()` and `ontl_catalog()`, with fixtures and tests.
2. `ontl_meta()` and type parsing.
3. `ontl_get()`: filters, pagination, vector filters, progress, errors.
4. `ontl_download()` with caching and the Latin-1 reader.
5. README with a worked example (PRF crashes on one highway), a vignette,
   and the pkgdown site.
6. GitHub Actions: R-CMD-check on macOS, Windows and Linux, and a weekly
   run of the live tests.

## Risks and open questions

- **The API may change.** It is internal to the ONTL site. Email
  ontl@infrasa.gov.br to ask whether the public endpoints are meant to be
  stable and whether there are rate limits.
- **Rate limits are unknown.** Test with throttling before running long
  queries.
- **Ordering and field selection are unknown.** Try `order_by`,
  `order_dir` and a column-selection parameter; supporting `columns =`
  would cut payload size.
- **Full-history queries are slow.** All PRF crashes take about 2,250
  requests. Point users to `ontl_download()` in the docs and in a message
  when `total` is large.
- **The name is provisional.** Check CRAN and GitHub for clashes before
  the first release.
