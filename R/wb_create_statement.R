#' Create a Wikibase statement
#'
#' Prepares or creates a statement with a simple character value
#' on an existing Wikibase item or property.
#'
#' @param session An authenticated session returned by [wb_login()].
#' @param entity_id A Wikibase item or property identifier.
#' @param property_id A Wikibase property identifier.
#' @param value A non-empty character scalar.
#' @param datatype An optional Wikibase datatype. If omitted, the
#'   datatype is retrieved from the property using `session`.
#' @param target Character string specifying the output destination,
#'   either `"json"` or `"wikibase"`. Defaults to `"json"`.
#' @param path An optional output filename for the JSON payload.
#'
#' @details
#' Currently supports string, external-id, url and commonsMedia
#' datatypes. Structured datatypes are not supported.
#'
#' JSON output contains the proposed statement creation parameters
#' without authentication credentials.
#'
#' Wikibase output validates the datatype against the repository
#' before creating the statement.
#'
#' @return For JSON output, a character string of class `json`.
#'   For Wikibase output, a list containing the created statement.
#'
#' @seealso [wb_create_entity()], [wb_get_entity()], [wb_login()]
#' @export
#'
#' @examples
#' wb_create_statement(
#'   entity_id = "P1",
#'   property_id = "P84",
#'   value = "http://www.wikidata.org/entity/P31",
#'   datatype = "url",
#'   target = "json"
#' )
wb_create_statement <- function(
  session = NULL,
  entity_id,
  property_id,
  value,
  datatype = NULL,
  target = c("json", "wikibase"),
  path = NULL
) {
  target <- match.arg(target)

  # Validate entity and property identifiers.
  if (!is.character(entity_id) || length(entity_id) != 1L ||
    is.na(entity_id) || !grepl("^[QP][1-9][0-9]*$", entity_id)) {
    abort_argument(
      "entity_id", "Expected a Wikibase item or property identifier."
    )
  }

  if (!is.character(property_id) || length(property_id) != 1L ||
    is.na(property_id) || !grepl("^P[1-9][0-9]*$", property_id)) {
    abort_argument(
      "property_id", "Expected a Wikibase property identifier."
    )
  }

  # Validate the session and output filename.
  if ((target == "wikibase" || is.null(datatype)) &&
    !inherits(session, "wikibase_session")) {
    abort_argument(
      "session", "An authenticated Wikibase session is required."
    )
  }

  if (!is.null(path) &&
    (!is.character(path) || length(path) != 1L ||
      is.na(path) || !nzchar(trimws(path)))) {
    abort_argument("path", "An output filename is required.")
  }

  if (target == "wikibase" && !is.null(path)) {
    abort_argument(
      "path", "An output filename is only supported for JSON."
    )
  }

  # Validate explicitly supplied statement values and datatypes.
  if (!is.null(datatype)) {
    create_statement_value(value, datatype)
  }

  # Retrieve and validate the repository datatype.
  if (is.null(datatype) || target == "wikibase") {
    property <- wb_get_entity(
      id = property_id,
      session = session,
      policy = "api-only"
    )

    if (!identical(property$type, "property") ||
      !identical(property$id, property_id) ||
      is.null(property$datatype)) {
      cli::cli_abort(
        "Could not retrieve property {property_id} and its datatype."
      )
    }

    if (!is.null(datatype) &&
      !identical(datatype, property$datatype)) {
      cli::cli_abort(
        c(
          "Property datatype mismatch.",
          "x" = "Supplied datatype: {datatype}",
          "i" = "Repository datatype: {property$datatype}"
        )
      )
    }

    datatype <- property$datatype
  }

  # Prepare the statement creation parameters.
  payload <- list(
    entity = entity_id,
    property = property_id,
    snaktype = "value",
    value = as.character(create_statement_value(value, datatype))
  )

  if (target == "json") {
    return(copy_entity_json(payload = payload, path = path))
  }

  # Create the statement.
  response <- session$request |>
    httr2::req_method("POST") |>
    httr2::req_body_form(
      action = "wbcreateclaim",
      entity = payload$entity,
      property = payload$property,
      snaktype = payload$snaktype,
      value = payload$value,
      token = session$csrf_token,
      format = "json"
    ) |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  # Report API errors.
  if (!is.null(response$error)) {
    error <- response$error

    details <- vapply(
      error$messages,
      function(x) {
        paste(
          x$name,
          paste(unlist(x$parameters), collapse = ", "),
          sep = ": "
        )
      },
      character(1)
    )

    cli::cli_abort(
      c(
        "Wikibase statement creation failed.",
        "x" = "API error code: {error$code}",
        "i" = "{error$info}",
        "i" = "Entity: {entity_id}",
        "i" = "Property: {property_id}",
        "i" = "Repository: {session$url}",
        stats::setNames(details, rep("i", length(details)))
      ),
      class = "wikibaser_api_error",
      api_error = error
    )
  }

  if (is.null(response$claim$id)) {
    cli::cli_abort(
      "The API did not return a created statement.",
      class = "wikibaser_api_error",
      api_response = response
    )
  }

  response$claim
}
