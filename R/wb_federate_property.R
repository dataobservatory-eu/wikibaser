#' Federate a Wikibase property
#'
#' Establishes a reviewed semantic correspondence between properties
#' in independently governed Wikibase repositories.
#'
#' @param source_id Source property identifier.
#' @param target_id Target property identifier. If `NULL`, a new
#'   property is prepared or created. For JSON output, a simulated
#'   property identifier (SID) may be supplied.
#' @param source_session,target_session Optional authenticated
#'   Wikibase sessions returned by [wb_login()].
#' @param source_url,target_url Optional Wikibase API endpoints.
#' @param source_namespace,target_namespace Canonical entity
#'   namespaces, including the trailing separator.
#' @param equivalence_source_pid,equivalence_target_pid Local
#'   properties representing property equivalence. If `NULL`,
#'   the corresponding statement is omitted.
#' @param property_relationship Semantic relationship. Currently
#'   only `"owl:equivalentProperty"` is supported.
#' @param match_languages Languages in which labels and descriptions
#'   must be identical.
#' @param target Output destination: `"json"` or `"wikibase"`.
#' @param path Optional output filename for JSON.
#'
#' @details
#' The default semantic profile represents owl:equivalentProperty.
#' Existing properties must have identical datatypes, labels and
#' descriptions in the selected languages.
#'
#' If the target property does not exist, it is prepared or created
#' using the source datatype and descriptive metadata in the
#' selected languages.
#'
#' JSON previews of new properties use simulated property
#' identifiers (SIDs), defaulting to `S1`. Simulated identifiers
#' must never be submitted to a live Wikibase API.
#'
#' Semantic equivalence must be warranted by the caller.
#' Reciprocal writes are independent and not transactional.
#'
#' @return JSON describing the proposed federation, or a list
#'   containing the results of the federation operation.
#' @seealso [wb_get_entity()], [wb_create_entity()],
#'   [wb_create_statement()]
#' @export
wb_federate_property <- function(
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
  property_relationship = "owl:equivalentProperty",
  match_languages = "en",
  target = c("json", "wikibase"),
  path = NULL
) {
  target <- match.arg(target)

  # Validate and normalise property identifiers.
  source_id <- validate_identifier_syntax(source_id, "wikibase")

  if (!is.null(target_id)) {
    target_id <- validate_identifier_syntax(target_id, target)
  }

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
    source_id = source_id,
    equivalence_source_pid = equivalence_source_pid,
    equivalence_target_pid = equivalence_target_pid
  )

  for (argument in names(identifiers)) {
    id <- identifiers[[argument]]

    if (!is.null(id) && !startsWith(id, "P")) {
      abort_argument(argument, "Expected a property identifier.")
    }
  }

  if (!is.null(target_id) && !grepl("^[PS]", target_id)) {
    abort_argument("target_id", "Expected a PID or SID.")
  }

  create_property <- is.null(target_id) ||
    startsWith(target_id, "S")

  # Validate the semantic profile.
  if (!identical(property_relationship, "owl:equivalentProperty")) {
    abort_argument(
      "property_relationship",
      "Only owl:equivalentProperty is currently supported."
    )
  }

  if (!is.character(match_languages) || !length(match_languages) ||
    anyNA(match_languages) ||
    any(!nzchar(trimws(match_languages))) ||
    anyDuplicated(match_languages)) {
    abort_argument(
      "match_languages", "Expected unique language codes."
    )
  }

  # Validate property identifiers.
  identifiers <- list(
    source_id = source_id,
    target_id = target_id,
    equivalence_source_pid = equivalence_source_pid,
    equivalence_target_pid = equivalence_target_pid
  )

  for (argument in names(identifiers)) {
    id <- identifiers[[argument]]

    if (is.null(id) && argument != "source_id") {
      next
    }

    if (!is.character(id) || length(id) != 1L ||
      is.na(id) || !grepl("^P[1-9][0-9]*$", id)) {
      abort_argument(argument, "Expected a property identifier.")
    }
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
    if ((create_property || !is.null(equivalence_target_pid)) &&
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

    if (!is.character(namespace) || length(namespace) != 1L ||
      is.na(namespace) ||
      !grepl("^https?://[^[:space:]]+[/#]$", namespace)) {
      abort_argument(argument, "Expected a canonical namespace.")
    }
  }

  # Retrieve the source property.
  source <- wb_get_entity(
    id = source_id,
    session = source_session,
    url = source_url,
    policy = "api-only"
  )

  if (!identical(source$type, "property") ||
    !identical(source$id, source_id) ||
    is.null(source$datatype)) {
    cli::cli_abort("Could not retrieve the source property.")
  }

  # Extract descriptive metadata in the selected languages.
  extract_terms <- function(entity, field) {
    values <- vapply(
      match_languages,
      function(language) {
        value <- entity[[field]][[language]]$value

        if (is.null(value)) {
          cli::cli_abort(
            "Missing {field} in language {language}."
          )
        }

        value
      },
      character(1)
    )

    stats::setNames(values, match_languages)
  }

  labels <- extract_terms(source, "labels")
  descriptions <- extract_terms(source, "descriptions")

  # Retrieve and compare an existing target property.
  if (!create_property) {
    destination <- wb_get_entity(
      id = target_id,
      session = target_session,
      url = target_url,
      policy = "api-only"
    )

    if (!identical(destination$type, "property") ||
      !identical(destination$id, target_id)) {
      cli::cli_abort("Could not retrieve the target property.")
    }

    if (!identical(source$datatype, destination$datatype)) {
      cli::cli_abort("Property datatypes must be identical.")
    }

    if (!identical(labels, extract_terms(destination, "labels"))) {
      cli::cli_abort("Property labels must be identical.")
    }

    if (!identical(
      descriptions,
      extract_terms(destination, "descriptions")
    )) {
      cli::cli_abort("Property descriptions must be identical.")
    }
  }

  # Validate the equivalence properties before any writes.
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
  if (!(create_property && target == "json")) {
    validate_equivalence(
      equivalence_target_pid, target_session, target_url
    )
  }

  # Prepare or create a new target property.
  creation <- NULL

  if (create_property) {
    creation <- wb_create_entity(
      session = target_session,
      type = "property",
      labels = labels,
      descriptions = descriptions,
      datatype = source$datatype,
      target = target
    )

    if (target == "json") {
      creation <- jsonlite::fromJSON(
        creation,
        simplifyVector = FALSE
      )

      if (is.null(target_id)) {
        target_id <- "S1"
      } # simulated

      destination <- list(
        id = target_id,
        claims = list()
      )
    } else {
      target_id <- creation$id
      destination <- creation
    }
  }

  # Construct canonical property URIs.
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

    if (target == "json" && startsWith(entity$id, "S")) {
      # simulated result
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
    property_relationship = property_relationship,
    source_id = source_id,
    target_id = target_id,
    source_uri = source_uri,
    target_uri = target_uri,
    datatype = source$datatype,
    match_languages = match_languages,
    simulated = startsWith(target_id, "S"),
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
