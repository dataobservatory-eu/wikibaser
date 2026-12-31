#' Retrieve a native Wikibase entity serialisation
#'
#' Downloads an entity through the Wikibase Special:EntityData
#' endpoint and saves the original response without interpretation
#' or transformation.
#'
#' @param id A Wikibase item, property or lexeme identifier,
#'   such as `"Q42"`, `"P31"` or `"L1"`.
#' @param session An optional authenticated Wikibase session
#'   returned by [wb_login()].
#' @param url An optional MediaWiki API URL. Defaults to the
#'   session URL or the Wikidata API.
#' @param format Character string specifying the serialisation:
#'   `"ttl"` (Turtle), `"nt"` (N-Triples), `"n3"` (Notation3),
#'   `"rdf"` (RDF/XML), `"jsonld"` (JSON-LD) or `"json"`
#'   (native Wikibase JSON).
#' @param path An existing directory in which to save the
#'   downloaded file. Defaults to [tempdir()].
#'
#' @details
#' Available serialisations depend on the configuration of the
#' Wikibase repository. The response is saved without parsing,
#' semantic validation or transformation.
#'
#' If a file with the same name already exists in `path`,
#' it is overwritten after successful retrieval.
#'
#' @returns A character scalar containing the path to the
#'   downloaded entity file.
#' @seealso [wb_get_entity()], [wb_list_entities()], [wb_login()]
#' @export
#'
#' @examples
#' \donttest{
#' ttl_file <- wb_get_entity_data("Q42")
#' json_file <- wb_get_entity_data("Q42", format = "json")
#'
#' file.exists(ttl_file)
#' file.exists(json_file)
#'
#' unlink(c(ttl_file, json_file))
#' }
wb_get_entity_data <- function(
  id,
  session = NULL,
  url = NULL,
  format = c("ttl", "nt", "n3", "rdf", "jsonld", "json"),
  path = tempdir()
) {
  format <- match.arg(format)

  if (!is.character(id) || length(id) != 1L ||
    is.na(id) || !grepl("^[QPL][1-9][0-9]*$", id)) {
    abort_argument(
      "id",
      "{.arg id} must be an item, property or lexeme identifier."
    )
  }

  if (!is.character(path) || length(path) != 1L ||
    is.na(path) || !nzchar(path) || !dir.exists(path)) {
    abort_argument(
      "path", "{.arg path} must be an existing directory."
    )
  }

  url <- resolve_entity_source(session, url, cache = NULL)

  if (!is.character(url) || length(url) != 1L ||
    is.na(url) || !grepl("/api\\.php$", url)) {
    abort_invalid_api_url()
  }

  entity_url <- sub("/api\\.php$", "/index.php", url)

  req <- if (is.null(session)) {
    httr2::request(entity_url)
  } else {
    httr2::req_url(session$request, entity_url)
  }

  resp <- req |>
    httr2::req_method("GET") |>
    httr2::req_url_query(
      title = paste0("Special:EntityData/", id, ".", format)
    ) |>
    httr2::req_perform()

  content_type <- httr2::resp_content_type(resp)

  expected_types <- switch(format,
    ttl = "text/turtle",
    nt = c("application/n-triples", "text/plain"),
    n3 = "text/n3",
    rdf = "application/rdf+xml",
    jsonld = "application/ld+json",
    json = "application/json"
  )

  if (length(content_type) != 1L ||
    !content_type %in% expected_types) {
    abort_http(
      paste0("Unexpected response media type for ", format, ".")
    )
  }

  body <- httr2::resp_body_raw(resp)

  file <- file.path(path, paste0(id, ".", format))
  writeBin(body, file)

  file
}
