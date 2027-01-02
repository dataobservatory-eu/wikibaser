#' Project a Wikibase entity graph into wide form
#'
#' Creates an entity-oriented relational projection of a selected
#' Wikibase RDF graph.
#'
#' @param graph A character vector of N-Triples statements, typically
#'   returned by [wb_get_entity_graph()].
#' @param id A character vector of root entity identifiers.
#'   All identifiers must belong to the same repository and entity type.
#' @param language_codes A character vector of language codes.
#'   The first language is used for property and entity value labels.
#' @param separator A character scalar used to separate multiple values
#'   within a cell.
#' @param as The output representation: `"dataset_df"`, `"tibble"`
#'   or `"data.frame"`.
#' @param dataset_title An optional character scalar giving the title
#'   of the derived dataset.
#' @param data_creator An optional [utils::person()] object identifying
#'   one or more creators of the source data.
#' @param data_curator An optional [utils::person()] object identifying
#'   one or more curators of the derived dataset.
#'
#' @details
#' Each row represents a Wikibase entity. Property identifiers become
#' variable names, and property labels become variable labels.
#'
#' All values are represented as character vectors. Referenced entities
#' are represented by their labels in the first selected language,
#' or by their URIs when no such label is available.
#'
#' Missing values are represented by `NA_character_`.
#' Multiple values are concatenated using `separator`.
#'
#' The `dataset_df` representation retains variable labels, concept
#' URIs, the row identifier namespace and bibliographic metadata.
#' Creator and curator roles are preserved using the MARC relator
#' codes supported by [utils::person()].
#'
#' Plain rectangular representations include variable labels in
#' their first row but do not retain bibliographic metadata.
#'
#' This projection is not a lossless representation of the RDF graph.
#'
#' @returns A dataset_df, tibble or data.frame.
#' @seealso [wb_get_entity_graph()]
#' @export
#'
#' @examples
#' \donttest{
#' graph <- wb_get_entity_graph(
#'   "Q42",
#'   language_codes = c("en", "hu")
#' )
#'
#' pivot_wide(
#'   graph,
#'   id = "Q42", language_codes = c("en", "hu"),
#'   dataset_title = "Douglas Adams: Wikidata entity projection",
#'   data_creator = person(
#'     family = "Wikidata contributors", role = "cre"
#'   )
#' )
#' }
pivot_wide <- function(
  graph, id, language_codes = "en", separator = "|",
  as = c("dataset_df", "tibble", "data.frame"),
  dataset_title = NULL, data_creator = NULL, data_curator = NULL
) {
  as <- match.arg(as)

  if (!is.character(id) || !length(id) || anyNA(id) ||
    any(!grepl("^[QPL][1-9][0-9]*$", id)) || anyDuplicated(id)) {
    abort_argument("id", "Expected unique Wikibase entity identifiers.")
  }

  entity_type <- unique(substr(id, 1, 1))

  if (length(entity_type) != 1L) {
    abort_argument("id", "Identifiers must have the same entity type.")
  }

  if (!is.character(language_codes) || !length(language_codes) ||
    anyNA(language_codes) ||
    any(!grepl("^[A-Za-z0-9]+(-[A-Za-z0-9]+)*$", language_codes))) {
    abort_argument("language_codes", "Expected valid language codes.")
  }

  if (!is.character(separator) || length(separator) != 1L ||
    is.na(separator) || !nzchar(separator)) {
    abort_argument("separator", "Expected a non-empty separator.")
  }

  if (!is.null(dataset_title) &&
    (!is.character(dataset_title) || length(dataset_title) != 1L ||
      is.na(dataset_title) || !nzchar(trimws(dataset_title)))) {
    abort_argument("dataset_title", "Expected a non-empty title.")
  }

  if (!is.null(data_creator) && !inherits(data_creator, "person")) {
    abort_argument("data_creator", "Expected a person object.")
  }

  if (!is.null(data_curator) && !inherits(data_curator, "person")) {
    abort_argument("data_curator", "Expected a person object.")
  }

  language_codes <- unique(tolower(language_codes))

  x <- unique(ntriples::parse_ntriples(graph, compact = FALSE))

  roots <- pivot_entity_roots(x, id)
  namespace <- unique(sub("[QPL][0-9]+$", "", roots))

  if (length(namespace) != 1L) {
    cli::cli_abort("Entities must belong to the same repository.")
  }

  metadata <- c(
    label = "http://www.w3.org/2000/01/rdf-schema#label",
    description = "http://schema.org/description",
    alias = "http://www.w3.org/2004/02/skos/core#altLabel"
  )

  mappings <- x[
    x$p == "http://wikiba.se/ontology#directClaim" &
      x$o_type == "iri",
  ]

  assertions <- x[
    x$s %in% roots & x$p %in% mappings$o,
  ]

  mappings <- unique(mappings[mappings$o %in% assertions$p, c("s", "o")])
  pids <- sub("^.*/", "", mappings$s)

  if (any(!grepl("^P[1-9][0-9]*$", pids)) ||
    anyDuplicated(pids) || anyDuplicated(mappings$o)) {
    cli::cli_abort("Invalid or ambiguous property mappings.")
  }

  index <- order(nchar(pids), pids)
  mappings <- mappings[index, , drop = FALSE]
  pids <- pids[index]

  primary_language <- language_codes[1]

  collapse <- function(values) {
    if (!length(values)) {
      return(NA_character_)
    }

    paste(values, collapse = separator)
  }

  get_label <- function(uri) {
    pivot_entity_metadata(
      x, uri, metadata[["label"]], primary_language, separator
    )
  }

  id_name <- paste0(entity_type, "ID")

  columns <- list(rowid = id)
  labels <- c(rowid = paste("Wikibase", id_name))
  concepts <- c(rowid = NA_character_)

  # Multilingual entity metadata
  for (language in language_codes) {
    for (field in names(metadata)) {
      column <- paste0(field, "_", language)

      columns[[column]] <- vapply(roots, function(root) {
        pivot_entity_metadata(
          x, root, metadata[[field]], language, separator
        )
      }, character(1), USE.NAMES = FALSE)

      labels[column] <- paste(language, field)
      concepts[column] <- metadata[[field]]
    }
  }

  # Direct property values
  for (i in seq_along(pids)) {
    pid <- pids[i]
    predicate <- mappings$o[i]
    property_uri <- mappings$s[i]

    property_label <- get_label(property_uri)

    labels[pid] <- if (is.na(property_label)) pid else property_label
    concepts[pid] <- property_uri

    property_values <- assertions[assertions$p == predicate, ]

    columns[[pid]] <- vapply(roots, function(root) {
      values <- property_values[property_values$s == root, ]

      display <- values$o
      references <- which(values$o_type == "iri")

      for (j in references) {
        value_label <- get_label(values$o[j])

        if (!is.na(value_label)) {
          display[j] <- value_label
        }
      }

      collapse(display)
    }, character(1), USE.NAMES = FALSE)
  }

  result <- tibble::as_tibble(columns)

  if (as == "dataset_df") {
    for (column in names(result)) {
      concept <- concepts[[column]]

      result[[column]] <- dataset::defined(
        result[[column]],
        label = labels[[column]],
        concept = if (is.na(concept)) NULL else concept,
        namespace = if (column == "rowid") namespace else NULL
      )
    }

    bibentry <- pivot_dataset_bibentry(
      dataset_title = dataset_title,
      data_creator = data_creator,
      data_curator = data_curator,
      namespace = namespace
    )

    return(do.call(
      dataset::dataset_df,
      c(as.list(result), list(dataset_bibentry = bibentry))
    ))
  }

  # Plain rectangular representations include a variable-label row.
  labels["rowid"] <- id_name

  result <- rbind(
    tibble::as_tibble(as.list(labels)),
    result
  )

  names(result)[names(result) == "rowid"] <- id_name

  if (as == "data.frame") {
    return(as.data.frame(result))
  }

  result
}


# Identify root entity URIs from their repository-local identifiers.
pivot_entity_roots <- function(x, id) {
  subjects <- unique(x$s[x$s_type == "iri"])

  vapply(id, function(entity_id) {
    candidates <- subjects[endsWith(subjects, paste0("/", entity_id))]

    if (length(candidates) != 1L) {
      cli::cli_abort(
        "Could not unambiguously identify entity {entity_id}."
      )
    }

    candidates
  }, character(1), USE.NAMES = FALSE)
}


# Extract literal metadata in an explicitly selected language.
pivot_entity_metadata <- function(
  x, uri, predicate, language, separator
) {
  selected <- which(
    x$s == uri & x$p == predicate &
      x$o_type == "literal" &
      tolower(x$o_language) == language
  )

  values <- unique(x$o[selected])

  if (!length(values)) {
    return(NA_character_)
  }

  paste(values, collapse = separator)
}


# Construct bibliographic metadata while preserving MARC relator roles.
pivot_dataset_bibentry <- function(
  dataset_title, data_creator, data_curator, namespace
) {
  if (is.null(dataset_title)) {
    dataset_title <- "Wikibase entity projection"
  }

  if (is.null(data_creator)) {
    if (namespace %in% c(
      "http://www.wikidata.org/entity/",
      "https://www.wikidata.org/entity/"
    )) {
      data_creator <- utils::person(
        family = "Wikidata contributors", role = "cre"
      )
    } else {
      data_creator <- utils::person(
        family = "Unknown", role = "cre"
      )
    }
  }

  people <- data_creator

  if (!is.null(data_curator)) {
    people <- c(people, data_curator)
  }

  dataset::datacite(
    Title = dataset_title,
    Creator = people,
    PublicationYear = format(Sys.Date(), "%Y"),
    Date = Sys.Date()
  )
}
