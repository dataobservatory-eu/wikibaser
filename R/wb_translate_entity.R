#' Translate Wikibase entity metadata
#'
#' Adds or updates linguistic metadata without modifying semantic
#' statements, qualifiers, references or entity datatypes.
#'
#' @param session An authenticated session returned by [wb_login()].
#' @param entity_id A Wikibase item or property identifier.
#' @param language Language code of the translated metadata.
#' @param label Translated label.
#' @param description Translated description.
#' @param aliases Character vector of translated aliases.
#' @param target Output destination, either `"json"` or `"wikibase"`.
#' @param path Optional output filename for JSON.
#'
#' @details
#' Only supplied linguistic metadata is modified. Arguments set
#' to `NULL` leave the corresponding metadata unchanged.
#' Supplied aliases replace existing aliases in the selected language.
#'
#' Translations must be supplied by the caller. The function does
#' not generate or verify translations.
#'
#' Individual metadata updates are independent and not transactional.
#'
#' @return JSON describing the proposed updates, or a named list
#'   of API responses.
#' @seealso [wb_create_entity()], [wb_federate_property()]
#' @export
wb_translate_entity <- function(
  session = NULL,
  entity_id,
  language,
  label = NULL,
  description = NULL,
  aliases = NULL,
  target = c("json", "wikibase"),
  path = NULL
) {
  target <- match.arg(target)
  entity_id <- validate_identifier_syntax(entity_id, "wikibase")

  # Validate the language --------------------------------------
  if (!is.character(language) || length(language) != 1L ||
    is.na(language) || !nzchar(trimws(language))) {
    abort_argument("language", "Expected a language code.")
  }

  # Validate the session ---------------------------------------
  if (target == "wikibase" &&
    !inherits(session, "wikibase_session")) {
    abort_argument(
      "session", "An authenticated Wikibase session is required."
    )
  }

  # Validate the output path -----------------------------------
  if (!is.null(path) &&
    (!is.character(path) || length(path) != 1L ||
      is.na(path) || !nzchar(trimws(path)))) {
    abort_argument("path", "Expected an output filename.")
  }

  if (target == "wikibase" && !is.null(path)) {
    abort_argument("path", "Only supported for JSON output.")
  }

  # Validate linguistic metadata -------------------------------
  terms <- list(
    label = label,
    description = description,
    aliases = aliases
  )

  for (argument in names(terms)) {
    value <- terms[[argument]]

    if (is.null(value)) {
      next
    }

    if (!is.character(value) || !length(value) ||
      anyNA(value) || any(!nzchar(trimws(value)))) {
      abort_argument(argument, "Expected non-empty text.")
    }

    if (argument != "aliases" && length(value) != 1L) {
      abort_argument(argument, "Expected a single string.")
    }
  }

  if (all(vapply(terms, is.null, logical(1)))) {
    cli::cli_abort("No translated metadata was supplied.")
  }

  if (!is.null(aliases) && any(grepl("|", aliases, fixed = TRUE))) {
    abort_argument("aliases", "Aliases cannot contain pipe characters.")
  }

  # Prepare metadata operations --------------------------------
  operations <- list()

  if (!is.null(label)) {
    operations$label <- list(
      action = "wbsetlabel",
      id = entity_id,
      language = language,
      value = label
    )
  }

  if (!is.null(description)) {
    operations$description <- list(
      action = "wbsetdescription",
      id = entity_id,
      language = language,
      value = description
    )
  }

  if (!is.null(aliases)) {
    operations$aliases <- list(
      action = "wbsetaliases",
      id = entity_id,
      language = language,
      set = paste(unique(aliases), collapse = "|")
    )
  }

  # Return JSON preview ----------------------------------------
  if (target == "json") {
    return(copy_entity_json(payload = operations, path = path))
  }

  # Submit linguistic metadata updates -------------------------
  results <- lapply(operations, function(operation) {
    request <- httr2::req_method(session$request, "POST")

    request <- do.call(
      httr2::req_body_form,
      c(
        list(request),
        operation,
        list(token = session$csrf_token, format = "json")
      )
    )

    response <- request |>
      httr2::req_perform() |>
      httr2::resp_body_json()

    if (!is.null(response$error)) {
      cli::cli_abort(
        c(
          "Wikibase translation failed.",
          resolve_api_error(response$error),
          "i" = "Entity: {entity_id}",
          "i" = "Language: {language}",
          "i" = "Action: {operation$action}",
          "i" = "Repository: {session$url}"
        ),
        class = "wikibaser_api_error",
        api_error = response$error
      )
    }

    response
  })

  results
}
