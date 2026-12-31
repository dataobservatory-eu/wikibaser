#' List Wikibase entities
#'
#' Enumerates existing items, properties and lexemes in a Wikibase
#' repository using the MediaWiki Action API.
#'
#' @param type Character vector of entity types: `"item"`, `"property"`
#'   or `"lexeme"`. By default, all supported types are enumerated.
#' @param session An optional authenticated Wikibase session
#'   returned by [wb_login()].
#' @param url An optional MediaWiki API URL. Defaults to the
#'   session URL or the Wikidata API.
#' @param from Optional inclusive lower numeric identifier bound.
#' @param to Optional inclusive upper numeric identifier bound.
#'
#' @details
#' Entity namespaces are discovered from the repository. Unsupported
#' namespaces are skipped when `type` is omitted. Explicitly requesting
#' an unsupported entity type results in an error.
#'
#' Redirect pages are excluded. Numeric bounds are applied independently
#' to each requested entity type.
#'
#' Lexeme forms and senses are not enumerated separately.
#'
#' @returns A tibble with columns `id`, `entity_type` and `page_id`,
#'   ordered by entity type and numeric identifier.
#' @seealso [wb_get_entity()], [wb_login()]
#' @export
#'
#' @examples
#' \donttest{
#' wb_list_entities(type = "property")
#' }
wb_list_entities <- function(
  type = c("item", "property", "lexeme"),
  session = NULL, url = NULL,
  from = NULL, to = NULL
) {
  default_type <- missing(type)
  supported_types <- c("item", "property", "lexeme")

  if (!is.character(type) || !length(type) || anyNA(type) ||
    !all(type %in% supported_types)) {
    abort_argument(
      "type", "{.arg type} must contain item, property or lexeme."
    )
  }

  type <- unique(type)

  for (arg in c("from", "to")) {
    value <- if (arg == "from") from else to

    if (!is.null(value) &&
      (!is.numeric(value) || length(value) != 1L ||
        !is.finite(value) || value < 1 || value != floor(value))) {
      abort_argument(
        arg, "{.arg {arg}} must be a positive whole number."
      )
    }
  }

  if (!is.null(from) && !is.null(to) && from > to) {
    abort_argument("from", "{.arg from} must not exceed {.arg to}.")
  }

  url <- resolve_entity_source(session, url, cache = NULL)
  req <- if (is.null(session)) httr2::request(url) else session$request

  req <- req |>
    httr2::req_method("GET") |>
    httr2::req_url_query(
      action = "query", format = "json", formatversion = 2
    )

  query <- function(req, ...) {
    body <- req |>
      httr2::req_url_query(...) |>
      httr2::req_perform() |>
      httr2::resp_body_json()

    if (!is.null(body$error)) {
      abort_api(resolve_api_error(body$error))
    }

    body
  }

  siteinfo <- query(req, meta = "siteinfo", siprop = "namespaces")
  namespaces <- siteinfo$query$namespaces

  canonical <- vapply(namespaces, function(x) {
    if (is.null(x$canonical)) "" else tolower(x$canonical)
  }, character(1))

  namespace_ids <- vapply(namespaces, function(x) {
    as.integer(x$id)
  }, integer(1))

  entity_namespaces <- c(
    item = NA_integer_, property = NA_integer_, lexeme = NA_integer_
  )

  for (entity_type in supported_types) {
    matches <- namespace_ids[canonical == entity_type]

    if (length(matches) == 1L) {
      entity_namespaces[entity_type] <- matches
    }
  }

  # Items may occupy the main namespace.
  if (is.na(entity_namespaces["item"]) &&
    0L %in% namespace_ids &&
    !is.na(entity_namespaces["property"])) {
    entity_namespaces["item"] <- 0L
  }

  unavailable <- type[is.na(entity_namespaces[type])]

  if (length(unavailable) && !default_type) {
    cli::cli_abort(
      "Entity namespaces unavailable: {.val {unavailable}}."
    )
  }

  type <- setdiff(type, unavailable)
  prefixes <- c(item = "Q", property = "P", lexeme = "L")

  result <- tibble::tibble(
    id = character(), entity_type = character(), page_id = integer()
  )

  for (entity_type in type) {
    continuation <- list()
    pages <- list()

    repeat {
      body <- do.call(query, c(
        list(
          req = req, list = "allpages",
          apnamespace = entity_namespaces[[entity_type]],
          apfilterredir = "nonredirects", aplimit = "max"
        ),
        continuation
      ))

      pages <- c(pages, body$query$allpages)
      continuation <- body$continue

      if (is.null(continuation)) break
    }

    if (!length(pages)) next

    ids <- vapply(pages, function(x) {
      sub("^.*:", "", x$title)
    }, character(1))

    page_ids <- vapply(pages, function(x) {
      as.integer(x$pageid)
    }, integer(1))

    valid <- grepl(
      paste0("^", prefixes[[entity_type]], "[1-9][0-9]*$"), ids
    )

    ids <- ids[valid]
    page_ids <- page_ids[valid]
    numbers <- as.numeric(sub("^[QPL]", "", ids))

    keep <- rep(TRUE, length(ids))
    if (!is.null(from)) keep <- keep & numbers >= from
    if (!is.null(to)) keep <- keep & numbers <= to

    rows <- tibble::tibble(
      id = ids[keep],
      entity_type = rep(entity_type, sum(keep)),
      page_id = page_ids[keep]
    )

    result <- rbind(result, rows[order(numbers[keep]), ])
  }

  result
}
