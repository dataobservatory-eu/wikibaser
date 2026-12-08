#' Create a Wikibase entity
#'
#' Prepares or creates an item or property with multilingual labels,
#' descriptions and aliases.
#'
#' @param session An authenticated session returned by [wb_login()].
#'   Required only when `target = "wikibase"`.
#' @param type Entity type, either `"item"` or `"property"`.
#' @param labels A named character vector of labels, with language
#'   codes as names.
#' @param descriptions An optional named character vector of
#'   descriptions, with language codes as names.
#' @param datatype The Wikibase datatype, required for properties.
#' @param aliases An optional named list of character vectors,
#'   with language codes as names. Each vector contains one or
#'   more aliases in the corresponding language.
#' @param target Character string specifying the output destination,
#'   either `"json"` or `"wikibase"`. Defaults to `"json"`.
#' @param path An optional output filename for the JSON payload.
#'
#' @details
#' JSON output contains the proposed entity data payload, not the
#' complete API request. It does not require authentication or
#' modify a Wikibase repository.
#'
#' Wikibase output creates a new entity in the authenticated
#' repository. The entity identifier is assigned by the repository.
#'
#' @return For JSON output, a character string of class `json`.
#'   If `path` is supplied, the payload is also written to a file.
#'   For Wikibase output, a list containing the created entity.
#'
#' @seealso [wb_login()], [wb_get_entity()], [wb_copy_entity()]
#' @importFrom httr2 req_method req_body_form req_perform
#' @importFrom httr2 resp_body_json
#' @importFrom cli cli_abort
#' @export
#' @export
#'
#' @examples
#' wb_create_entity(
#'   type = "property",
#'   datatype = "wikibase-item",
#'   labels = c(en = "instance of", nl = "instantie van"),
#'   descriptions = c(
#'     en = "class of which the subject is an instance",
#'     nl = "klasse waarvan het onderwerp een instantie is"
#'   ),
#'   aliases = list(
#'     en = c("is a", "has type"),
#'     nl = c("is een", "behoort tot klasse")
#'   ),
#'   target = "json"
#' )
wb_create_entity <- function(
  session = NULL,
  type = c("item", "property"),
  labels,
  descriptions = NULL,
  datatype = NULL,
  aliases = NULL,
  target = c("json", "wikibase"),
  path = NULL
) {
  type <- match.arg(type)
  target <- match.arg(target)

  if (target == "wikibase" &&
    !inherits(session, "wikibase_session")) {
    abort_argument(
      "session", "An authenticated Wikibase session is required."
    )
  }

  if (!is.null(path) &&
    (!is.character(path) || length(path) != 1L ||
      is.na(path) || !nzchar(trimws(path)))) {
    abort_argument(
      "path", "An output filename is required."
    )
  }

  if (target == "wikibase" && !is.null(path)) {
    abort_argument(
      "path", "An output filename is only supported for JSON."
    )
  }

  if (type == "property" &&
    (!is.character(datatype) || length(datatype) != 1L ||
      is.na(datatype) || !nzchar(trimws(datatype)))) {
    abort_argument(
      "datatype", "A property datatype is required."
    )
  }

  if (type == "item" && !is.null(datatype)) {
    abort_argument(
      "datatype", "Items cannot have a datatype."
    )
  }

  payload <- list(
    labels = create_entity_terms(labels, "labels")
  )

  if (!is.null(descriptions)) {
    # If descriptions exist, add them as entity terms
    payload$descriptions <- create_entity_terms(
      descriptions, "descriptions"
    )
  }

  if (!is.null(aliases)) {
    # If aliases exist, add them as entity terms
    payload$aliases <- create_entity_terms(aliases, "aliases")
  }

  if (type == "property") {
    payload$datatype <- datatype
  }

  if (target == "json") {
    return(copy_entity_json(payload = payload, path = path))
  }

  response <- session$request |>
    httr2::req_method("POST") |>
    httr2::req_body_form(
      action = "wbeditentity",
      new = type,
      data = copy_entity_json(payload),
      token = session$csrf_token,
      format = "json"
    ) |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  if (!is.null(response$error)) {
    error <- response$error

    code <- if (is.null(error$code)) {
      "unknown"
    } else {
      error$code
    }

    message <- if (is.null(error$info)) {
      "No explanatory message returned by the API."
    } else {
      error$info
    }

    cli::cli_abort(
      c(
        "Wikibase entity creation failed.",
        "x" = "API error code: {code}",
        "i" = "{message}",
        "i" = "Entity type: {type}",
        "i" = "Repository: {session$url}"
      ),
      class = "wikibaser_api_error",
      api_error = error
    )
  }

  if (is.null(response$entity$id)) {
    cli::cli_abort(
      "The API did not return a created entity.",
      class = "wikibaser_api_error",
      api_response = response
    )
  }

  response$entity
}
