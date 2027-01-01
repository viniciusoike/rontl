# Catalog --------------------------------------------------------------------

#' List the datasets in the ONTL catalog
#'
#' `ontl_catalog()` downloads the full catalog. `ontl_search()` keeps the
#' datasets whose name, description or slug matches a pattern.
#'
#' ONTL files some datasets under two folders. Those appear once per folder,
#' with the same `slug`.
#'
#' @param pattern A regular expression. Matching ignores case and accents, so
#'   `"pedagio"` finds "Pedágio".
#'
#' @return A tibble with one row per catalog entry and the columns below.
#'
#'   - `id`: numeric id of the entry.
#'   - `slug`: name of the dataset in the API.
#'   - `name` and `description`: title and summary, in Portuguese.
#'   - `folder`: path of the entry in the catalog, separated by `" > "`.
#'   - `dashboard_link`: address of the ONTL dashboard.
#'   - `bulk_file`: name of the full-history file, or `NA` when ONTL does not
#'     publish one.
#' @export
#' @examplesIf interactive()
#' ontl_catalog()
#'
#' ontl_search("pedagio")
ontl_catalog <- function() {
  catalog <- fetch_catalog()
  return(catalog)
}

#' @rdname ontl_catalog
#' @export
ontl_search <- function(pattern) {
  check_string(pattern)
  pattern <- strip_accents(pattern)
  check_regex(pattern)
  catalog <- fetch_catalog()

  matches <- function(text) {
    return(grepl(pattern, strip_accents(text), ignore.case = TRUE))
  }
  # Slugs often keep the common word when ONTL's titles use another, such as
  # "acidente" for a dataset titled "Sinistros".
  found <- matches(catalog$name) |
    matches(catalog$description) |
    matches(catalog$slug)
  return(catalog[found, ])
}

#' Download and flatten the catalog tree
#' @noRd
fetch_catalog <- function(call = rlang::caller_env()) {
  tree <- ontl_request("api/gerencial/tree", call = call)
  # A JSON array of nodes has no names; anything else is a new format.
  if (!is.list(tree) || !is.null(names(tree))) {
    abort_response(call)
  }
  entries <- flatten_nodes(tree, call = call)

  text <- function(field) {
    values <- vapply(entries, \(x) text_or_na(x[[field]]), character(1))
    return(values)
  }
  catalog <- tibble::tibble(
    id = vapply(entries, \(x) as.integer(x$id), integer(1)),
    slug = text("api_link"),
    name = text("name"),
    folder = text("folder"),
    description = text("description"),
    dashboard_link = text("dashboard_link"),
    bulk_file = text("downloads_link")
  )
  return(catalog)
}

#' Collect the dataset nodes of a tree, depth first
#'
#' The slug comes from `api_link`, because the node's own `slug` is null for
#' some datasets.
#'
#' @param nodes List of nodes, each a folder or a dataset.
#' @param folder Names of the folders above `nodes`.
#' @param call Environment for the error raised by an unexpected node.
#' @return A flat list with one element per dataset.
#' @noRd
flatten_nodes <- function(nodes, folder = character(), call) {
  entries <- lapply(nodes, function(node) {
    if (!is_node(node)) {
      abort_response(call)
    }
    if (identical(node$type, "dataset")) {
      fields <- c(
        "api_link",
        "description",
        "dashboard_link",
        "downloads_link"
      )
      entry <- c(
        list(
          id = node$id,
          name = node$name,
          folder = paste(folder, collapse = " > ")
        ),
        node$dataset[fields]
      )
      return(list(entry))
    }
    return(flatten_nodes(node$children, c(folder, node$name), call))
  })
  return(unlist(entries, recursive = FALSE))
}

#' Is this a folder, or a dataset with an id and a slug?
#' @noRd
is_node <- function(node) {
  if (!is.list(node) || !rlang::is_string(node$name)) {
    return(FALSE)
  }
  is_folder <- identical(node$type, "folder")
  is_dataset <- identical(node$type, "dataset") &&
    rlang::is_integerish(node$id, n = 1) &&
    is.list(node$dataset) &&
    rlang::is_string(node$dataset$api_link) &&
    nzchar(node$dataset$api_link)
  return(is_folder || is_dataset)
}

# Text helpers ---------------------------------------------------------------

#' A trimmed string, with `NA` for null and empty values
#' @noRd
text_or_na <- function(x) {
  if (is.null(x) || !nzchar(trimws(x))) {
    return(NA_character_)
  }
  return(trimws(x))
}

#' Replace accented Portuguese letters with plain ones
#'
#' Handles both ways Unicode writes an accent: as one letter, or as a plain
#' letter followed by a combining mark.
#' @noRd
strip_accents <- function(x) {
  accented <- paste0(
    "\u00e1\u00e0\u00e2\u00e3\u00e9\u00ea\u00ed\u00f3\u00f4\u00f5\u00fa\u00fc\u00e7",
    "\u00c1\u00c0\u00c2\u00c3\u00c9\u00ca\u00cd\u00d3\u00d4\u00d5\u00da\u00dc\u00c7"
  )
  plain <- "aaaaeeiooouucAAAAEEIOOOUUC"
  x <- chartr(accented, plain, x)
  return(gsub("[\u0300-\u036f]", "", x))
}
