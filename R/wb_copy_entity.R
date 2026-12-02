#' Copy an entity between Wikibase repositories
#'
#' Prepares selected descriptive metadata and statements for transfer
#' between Wikibase repositories, either as a reviewable representation
#' or as an entity creation or update operation.
#'
#' @param source_id A source Wikibase entity identifier.
#' @param target_id A target Wikibase entity identifier. If `NULL`,
#'   the transfer is intended to create a new entity.
#' @param default_language The primary language of the descriptive
#'   metadata. Defaults to `"en"`.
#' @param further_languages An optional character vector of additional
#'   language codes.
#' @param pids An optional character vector of source property
#'   identifiers selecting statements for transfer. Use `"all"`
#'   to select all mapped properties.
#' @param mapping A named list mapping source entity identifiers
#'   to target entity identifiers.
#' @param mode Character string specifying the scope of the transfer.
#'   One of `"label_description"`, `"label_description_alias"`,
#'   `"label_description_pids"` or `"label_description_all"`.
#' @param source_url An optional source Wikibase API endpoint.
#' @param source_session An optional authenticated source Wikibase
#'   session returned by [wb_login()].
#' @param target_session An authenticated target Wikibase session.
#'   Optional when preparing a preview.
#' @param target Character string specifying the output destination.
#'   One of `"csv"`, `"json"` or `"wikibase"`.
#' @param path An optional output filename for CSV or JSON exports.
#' @param source_cache An optional source entity cache created with
#'   [wb_entity_cache()].
#' @param source_path An optional directory containing original
#'   source entity JSON files.
#'
#' @details
#' CSV output is a wide relational projection containing one row
#' per entity, with language-specific descriptive columns.
#' Datatypes are omitted.
#'
#' JSON output preserves the nested Wikibase representation of the
#' selected metadata, including individual aliases and the datatype
#' required for property creation.
#'
#' The JSON representation contains the proposed entity data payload,
#' not the complete API request. Source and target identifiers,
#' authentication credentials and API endpoints are not included.
#'
#' Currently, CSV and JSON previews of labels, descriptions and
#' aliases are implemented for items and properties. Neither
#' destination modifies the target repository.
#'
#' @returns For CSV output, a one-row tibble containing the selected
#'   metadata. For JSON output, a character string of class `json`
#'   containing the nested entity data payload.
#'   If `path` is supplied, the result is also written to a file.
#'
#' @seealso [wb_get_entity()], [wb_entity_description()],
#'   [wb_entity_assertions()], [wb_login()]
#'
#' @export
#'
#' @examples
#' source_path <- system.file(
#'   "extdata", "wikidata-cache", package = "wikibaser"
#' )
#'
#' wb_copy_entity(
#'   source_id = "Q42",
#'   further_languages = c("hu", "nl"),
#'   mode = "label_description_alias",
#'   target = "csv",
#'   source_path = source_path
#' )
#'
#' wb_copy_entity(
#'   source_id = "Q42",
#'   mode = "label_description_alias",
#'   target = "json",
#'   source_path = source_path
#' )
wb_copy_entity <- function(
    source_id, target_id = NULL,
    default_language = "en", further_languages = NULL,
    pids = NULL, mapping = NULL,
    mode = c("label_description", "label_description_alias",
             "label_description_pids", "label_description_all"),
    source_url = NULL, source_session = NULL, target_session = NULL,
    target = c("csv", "json", "wikibase"), path = NULL,
    source_cache = NULL, source_path = NULL
) {
  mode <- match.arg(mode)
  target <- match.arg(target)
  
  # Validate entity identifiers.
  if (!is.character(source_id) || length(source_id) != 1L ||
      is.na(source_id) || !grepl("^[QPL][1-9][0-9]*$", source_id)) {
    abort_argument(
      "source_id",
      "{.arg source_id} must be a Wikibase entity identifier."
    )
  }
  
  if (!is.null(target_id) &&
      (!is.character(target_id) || length(target_id) != 1L ||
       is.na(target_id) || !grepl("^[QPL][1-9][0-9]*$", target_id))) {
    abort_argument(
      "target_id",
      "{.arg target_id} must be a Wikibase entity identifier."
    )
  }
  
  if (!is.null(target_id) &&
      substr(source_id, 1L, 1L) != substr(target_id, 1L, 1L)) {
    abort_argument(
      "target_id",
      "Source and target entities must have the same entity type."
    )
  }
  
  # Validate languages.
  if (!is.character(default_language) ||
      length(default_language) != 1L ||
      is.na(default_language) || !nzchar(trimws(default_language))) {
    abort_argument(
      "default_language",
      "{.arg default_language} must be a language code."
    )
  }
  
  if (!is.null(further_languages) &&
      (!is.character(further_languages) || anyNA(further_languages) ||
       any(!nzchar(trimws(further_languages))))) {
    abort_argument(
      "further_languages",
      "{.arg further_languages} must be a vector of language codes."
    )
  }
  
  languages <- unique(c(default_language, further_languages))
  
  # Validate the output filename.
  if (!is.null(path) &&
      (!is.character(path) || length(path) != 1L ||
       is.na(path) || !nzchar(trimws(path)))) {
    abort_argument(
      "path",
      "{.arg path} must be an output filename."
    )
  }
  
  # Determine the entity type.
  entity_type <- switch(
    substr(source_id, 1L, 1L),
    Q = "item", P = "property", L = "lexeme"
  )
  
  if (entity_type == "lexeme") {
    cli::cli_abort("Lexeme copying is not yet implemented.")
  }
  
  # Check the currently implemented functionality.
  if (target == "wikibase") {
    cli::cli_abort("The {.val {target}} destination is not yet implemented.")
  }
  
  if (mode %in% c("label_description_pids", "label_description_all")) {
    cli::cli_abort("Statement copying is not yet implemented.")
  }
  
  if (!is.null(pids) || !is.null(mapping)) {
    cli::cli_abort("Statement selection and mapping are not yet implemented.")
  }
  
  # Retrieve the original source entity.
  source <- wb_get_entity(
    id = source_id, session = source_session, url = source_url,
    cache = source_cache, path = source_path
  )
  
  if (!identical(source$type, entity_type)) {
    cli::cli_abort("The retrieved entity has an unexpected entity type.")
  }
  
  # Prepare the descriptive payload.
  payload <- copy_entity_terms(
    entity = source, languages = languages, mode = mode
  )
  
  # Include the datatype for property creation.
  if (entity_type == "property" && is.null(target_id)) {
    payload$datatype <- source$datatype
  }
  
  # TODO: Validate against the target repository, if available.
  # TODO: Transform selected statements using the mapping.
  # TODO: Create or update the target entity.
  
  # Export the nested JSON payload.
  if (target == "json") {
    return(copy_entity_json(payload = payload, path = path))
  }
  
  # Create the wide relational preview.
  result <- copy_entity_preview(
    payload = payload, source_id = source_id,
    target_id = target_id, languages = languages, mode = mode
  )
  
  if (!is.null(path)) {
    utils::write.csv(
      result, file = path, row.names = FALSE,
      na = "", fileEncoding = "UTF-8"
    )
  }
  
  result
}