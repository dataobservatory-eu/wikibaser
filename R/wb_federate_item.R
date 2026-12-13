#' Federate a Wikibase item
#'
#' Establishes a reviewed semantic correspondence between items
#' in independently governed Wikibase repositories.
#'
#' @param source_id Source item identifier (QID).
#' @param target_id Target item identifier. If `NULL`, a new
#'   item is prepared or created. For JSON output, a simulated
#'   item identifier (RID) may be supplied.
#' @param source_session,target_session Optional authenticated
#'   Wikibase sessions returned by [wb_login()].
#' @param source_url,target_url Optional Wikibase API endpoints.
#' @param source_namespace,target_namespace Canonical entity
#'   namespaces, including the trailing separator.
#' @param equivalence_source_pid,equivalence_target_pid Local
#'   properties representing item identity. If `NULL`,
#'   the corresponding statement is omitted.
#' @param item_relationship Semantic relationship. Currently
#'   only `"owl:sameAs"` is supported.
#' @param match_languages Languages selected for metadata
#'   extraction and comparison.
#' @param match_metadata Logical. Require identical labels and
#'   descriptions for existing items in the selected languages.
#'   Defaults to `FALSE`.
#' @param target Output destination: `"json"` or `"wikibase"`.
#' @param path Optional output filename for JSON.
#'
#' @details
#' The default semantic profile represents owl:sameAs.
#' Item identity must be warranted by the caller.
#'
#' Identical labels and descriptions are neither necessary nor
#' sufficient to establish item identity. Setting
#' `match_metadata = TRUE` imposes an additional requirement
#' of identical linguistic metadata in the selected languages.
#'
#' If the target item does not exist, it is prepared or created
#' using the source labels and available descriptions in the
#' selected languages.
#'
#' JSON previews of new items use simulated item identifiers
#' (RIDs), defaulting to `R1`. Simulated identifiers must never
#' be submitted to a live Wikibase API.
#'
#' Item federation does not by itself warrant the transfer
#' of statements between repositories. Aliases and existing
#' semantic statements are not copied.
#'
#' Reciprocal writes are independent and not transactional.
#'
#' @return JSON describing the proposed federation, or a list
#'   containing the results of the federation operation.
#' @seealso [wb_federate_property()], [wb_create_item()],
#'   [wb_get_entity()], [wb_create_statement()]
#' @export
wb_federate_item <- function(
  source_id,
  target_id = NULL,
  source_session = NULL,
  target_session = NULL,
  source_url = NULL,
  target_url = NULL,
  source_namespace = NULL,
  target_namespace = NULL,
  equivalence_source_pid = NULL,
  equivalence_target_pid = NULL,
  item_relationship = "owl:sameAs",
  match_languages = "en",
  match_metadata = FALSE,
  target = c("json", "wikibase"),
  path = NULL
) {
  target <- match.arg(target)

  # Validate and normalise item identifiers.
  source_id <- validate_identifier_syntax(source_id, "wikibase")

  if (!is.null(target_id)) {
    target_id <- validate_identifier_syntax(target_id, target)
  }

  if (!startsWith(source_id, "Q")) {
    abort_argument("source_id", "Expected an item identifier.")
  }

  if (!is.null(target_id) && !grepl("^[QR]", target_id)) {
    abort_argument("target_id", "Expected a QID or RID.")
  }

  create_item <- is.null(target_id) ||
    startsWith(target_id, "R")

  # Validate equivalence property identifiers.
  if (!is.null(equivalence_source_pid)) {
    equivalence_source_pid <- validate_identifier_syntax(
      equivalence_source_pid, "wikibase"
    )
  }

  if (!is.null(equivalence_target_pid)) {
    equivalence_target_pid <- validate_identifier_syntax(
      equivalence_target_pid, "wikibase"
    )
  }

  identifiers <- list(
    equivalence_source_pid = equivalence_source_pid,
    equivalence_target_pid = equivalence_target_pid
  )

  for (argument in names(identifiers)) {
    id <- identifiers[[argument]]

    if (!is.null(id) && !startsWith(id, "P")) {
      abort_argument(argument, "Expected a property identifier.")
    }
  }

  # Validate the semantic profile.
  if (!identical(item_relationship, "owl:sameAs")) {
    abort_argument(
      "item_relationship",
      "Only owl:sameAs is currently supported."
    )
  }

  if (!is.character(match_languages) ||
    !length(match_languages) ||
    anyNA(match_languages) ||
    any(!nzchar(trimws(match_languages))) ||
    anyDuplicated(match_languages)) {
    abort_argument(
      "match_languages", "Expected unique language codes."
    )
  }

  if (!is.logical(match_metadata) ||
    length(match_metadata) != 1L ||
    is.na(match_metadata)) {
    abort_argument(
      "match_metadata", "Expected TRUE or FALSE."
    )
  }

  # Validate sessions.
  sessions <- list(
    source_session = source_session,
    target_session = target_session
  )

  for (argument in names(sessions)) {
    session <- sessions[[argument]]

    if (!is.null(session) &&
      !inherits(session, "wikibase_session")) {
      abort_argument(argument, "Expected a Wikibase session.")
    }
  }

  if (target == "wikibase") {
    if ((create_item || !is.null(equivalence_target_pid)) &&
      is.null(target_session)) {
      abort_argument(
        "target_session", "An authenticated session is required."
      )
    }

    if (!is.null(equivalence_source_pid) &&
      is.null(source_session)) {
      abort_argument(
        "source_session", "An authenticated session is required."
      )
    }

    if (is.null(equivalence_source_pid) &&
      is.null(equivalence_target_pid)) {
      cli::cli_abort("No equivalence property was supplied.")
    }
  }

  # Validate the output filename.
  if (!is.null(path) &&
    (!is.character(path) || length(path) != 1L ||
      is.na(path) || !nzchar(trimws(path)))) {
    abort_argument("path", "Expected an output filename.")
  }

  if (target == "wikibase" && !is.null(path)) {
    abort_argument("path", "Only supported for JSON output.")
  }

  # Resolve the default Wikidata namespace.
  if (is.null(source_namespace) &&
    is.null(source_session) && is.null(source_url)) {
    source_namespace <- "http://www.wikidata.org/entity/"
  }

  if (is.null(target_namespace) &&
    is.null(target_session) && is.null(target_url)) {
    target_namespace <- "http://www.wikidata.org/entity/"
  }

  namespaces <- list(
    source_namespace = source_namespace,
    target_namespace = target_namespace
  )

  for (argument in names(namespaces)) {
    namespace <- namespaces[[argument]]

    if (!is.character(namespace) ||
      length(namespace) != 1L ||
      is.na(namespace) ||
      !grepl("^https?://[^[:space:]]+[/#]$", namespace)) {
      abort_argument(argument, "Expected a canonical namespace.")
    }
  }

  # Retrieve the source item.
  source <- wb_get_entity(
    id = source_id,
    session = source_session,
    url = source_url,
    policy = "api-only"
  )

  if (!identical(source$type, "item") ||
    !identical(source$id, source_id)) {
    cli::cli_abort("Could not retrieve the source item.")
  }

  # Extract descriptive metadata in the selected languages.
  labels <- extract_entity_terms(
    source, "labels", match_languages,
    required = create_item || match_metadata
  )

  descriptions <- extract_entity_terms(
    source, "descriptions", match_languages
  )

  # Retrieve and optionally compare an existing target item.
  if (!create_item) {
    destination <- wb_get_entity(
      id = target_id,
      session = target_session,
      url = target_url,
      policy = "api-only"
    )

    if (!identical(destination$type, "item") ||
      !identical(destination$id, target_id)) {
      cli::cli_abort("Could not retrieve the target item.")
    }

    if (match_metadata) {
      if (!identical(
        labels,
        extract_entity_terms(
          destination, "labels", match_languages,
          required = TRUE
        )
      )) {
        cli::cli_abort("Item labels must be identical.")
      }

      if (!identical(
        descriptions,
        extract_entity_terms(
          destination, "descriptions", match_languages
        )
      )) {
        cli::cli_abort("Item descriptions must be identical.")
      }
    }
  }

  # Validate equivalence properties before any writes.
  validate_equivalence <- function(pid, session, url) {
    if (is.null(pid)) {
      return(invisible(NULL))
    }

    property <- wb_get_entity(
      id = pid,
      session = session,
      url = url,
      policy = "api-only"
    )

    if (!identical(property$type, "property") ||
      !identical(property$id, pid) ||
      !identical(property$datatype, "url")) {
      cli::cli_abort(
        "Equivalence property {pid} must have URL datatype."
      )
    }
  }

  validate_equivalence(
    equivalence_source_pid, source_session, source_url
  )

  # A simulated repository cannot be queried.
  if (!(create_item && target == "json")) {
    validate_equivalence(
      equivalence_target_pid, target_session, target_url
    )
  }

  # Prepare or create a new target item.
  creation <- NULL

  if (create_item) {
    creation_descriptions <- descriptions[!is.na(descriptions)]

    if (!length(creation_descriptions)) {
      creation_descriptions <- NULL
    }

    creation <- wb_create_item(
      session = target_session,
      labels = labels,
      descriptions = creation_descriptions,
      target = target
    )

    if (target == "json") {
      creation <- jsonlite::fromJSON(
        creation,
        simplifyVector = FALSE
      )

      if (is.null(target_id)) {
        target_id <- "R1"
      }

      destination <- list(
        id = target_id,
        claims = list()
      )
    } else {
      target_id <- creation$id
      destination <- creation
    }
  }

  # Construct canonical item URIs.
  source_uri <- paste0(source_namespace, source_id)
  target_uri <- paste0(target_namespace, target_id)

  # Detect existing equivalence statements.
  find_equivalence <- function(entity, pid, uri) {
    for (claim in entity$claims[[pid]]) {
      if (identical(claim$mainsnak$datavalue$value, uri) &&
        !identical(claim$rank, "deprecated")) {
        return(claim)
      }
    }

    NULL
  }

  # Prepare or create an equivalence statement.
  record_equivalence <- function(entity, pid, uri, session) {
    if (is.null(pid)) {
      return(NULL)
    }

    existing <- find_equivalence(entity, pid, uri)

    if (!is.null(existing)) {
      return(list(status = "existing", statement = existing))
    }

    if (target == "json" && startsWith(entity$id, "R")) {
      return(list(
        status = "simulated",
        statement = list(
          entity = entity$id,
          property = pid,
          snaktype = "value",
          value = as.character(create_statement_value(uri, "url"))
        )
      ))
    }

    statement <- wb_create_statement(
      session = session,
      entity_id = entity$id,
      property_id = pid,
      value = uri,
      datatype = "url",
      target = target
    )

    if (target == "json") {
      statement <- jsonlite::fromJSON(
        statement,
        simplifyVector = FALSE
      )
    }

    list(
      status = if (target == "json") "proposed" else "created",
      statement = statement
    )
  }

  # Record the semantic correspondence.
  result <- list(
    item_relationship = item_relationship,
    source_id = source_id,
    target_id = target_id,
    source_uri = source_uri,
    target_uri = target_uri,
    match_languages = match_languages,
    match_metadata = match_metadata,
    simulated = startsWith(target_id, "R"),
    creation = creation
  )

  result$target_statement <- record_equivalence(
    destination,
    equivalence_target_pid,
    source_uri,
    target_session
  )

  result$source_statement <- record_equivalence(
    source,
    equivalence_source_pid,
    target_uri,
    source_session
  )

  if (target == "json") {
    return(copy_entity_json(payload = result, path = path))
  }

  result
}
