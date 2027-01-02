#' Retrieve a selected Wikibase entity graph
#'
#' Retrieves the RDF representation of a Wikibase entity and selects
#' statements according to a declarative RDF profile.
#'
#' @inheritParams wb_get_entity_rdf
#' @param profile A character scalar identifying an installed selection
#'   profile. Currently, only `"entity-wide"` is supported.
#' @param language_codes A character vector of language codes used to
#'   select language-tagged literals. Use `NULL` to retain all languages.
#'
#' @details
#' The `entity-wide` profile retains entity labels, descriptions,
#' aliases, direct assertions, property mappings, property labels
#' and labels of referenced entities.
#'
#' Language selection includes subtags of the specified language codes.
#' Literals without language tags are retained.
#'
#' The original RDF terms are preserved. No datatype conversion,
#' label substitution, inference or relational projection is performed.
#'
#' Direct assertions represent the native Wikibase truthy projection.
#' Statement identifiers, qualifiers, references and structured value
#' representations are not retained by this profile.
#'
#' @returns A character vector of selected N-Triples statements.
#' @seealso [wb_get_entity_rdf()], [wb_get_entity_data()]
#' @export
#'
#' @examples
#' \donttest{
#' graph <- wb_get_entity_graph(
#'   "Q255",
#'   language_codes = c("en", "hu", "nl")
#' )
#' head(graph)
#' }
wb_get_entity_graph <- function(
  id, session = NULL, url = NULL,
  profile = "entity-wide", language_codes = "en",
  path = tempdir()
) {
  if (!identical(profile, "entity-wide")) {
    abort_argument("profile", "Unsupported graph selection profile.")
  }

  if (!is.null(language_codes) &&
    (!is.character(language_codes) || anyNA(language_codes) ||
      any(!grepl("^[A-Za-z0-9]+(-[A-Za-z0-9]+)*$", language_codes)))) {
    abort_argument("language_codes", "Expected valid language codes.")
  }

  profile_path <- system.file(
    "projections", "profiles", paste0(profile, ".nt"),
    package = "wikibaser"
  )

  if (!nzchar(profile_path)) {
    cli::cli_abort("The graph selection profile could not be found.")
  }

  rules <- readLines(profile_path, encoding = "UTF-8", warn = FALSE)

  triples <- wb_get_entity_rdf(
    id = id, session = session, url = url, path = path
  )

  select_entity_graph(
    triples = triples, id = id, rules = rules,
    profile = profile, language_codes = language_codes
  )
}


# Split serialised N-Triples without decoding RDF terms.
graph_triple_table <- function(triples) {
  triples <- unique(triples[!grepl("^\\s*(#|$)", triples)])

  pattern <- "^(\\S+)\\s+(<[^>]+>)\\s+(.*)\\s+\\.$"
  matches <- regmatches(triples, regexec(pattern, triples, perl = TRUE))

  if (any(lengths(matches) != 4L)) {
    cli::cli_abort("Unexpected N-Triples statement in the entity graph.")
  }

  if (!length(matches)) {
    return(tibble::tibble(
      subject = character(), predicate = character(),
      object = character(), triple = character()
    ))
  }

  terms <- do.call(rbind, matches)

  tibble::tibble(
    subject = terms[, 2], predicate = terms[, 3],
    object = terms[, 4], triple = triples
  )
}


# Identify the retrieved entity independently of its repository.
graph_root_entity <- function(x, id) {
  dataset <- x$subject[
    x$predicate == "<http://www.w3.org/1999/02/22-rdf-syntax-ns#type>" &
      x$object == "<http://schema.org/Dataset>"
  ]

  roots <- unique(x$object[
    x$subject %in% dataset &
      x$predicate == "<http://schema.org/about>"
  ])

  roots <- roots[endsWith(roots, paste0("/", id, ">"))]

  if (length(roots) != 1L) {
    cli::cli_abort("Could not identify the root entity {id}.")
  }

  roots
}


# Select language-tagged literals using basic language filtering.
graph_language_filter <- function(x, language_codes) {
  if (is.null(language_codes)) {
    return(rep(TRUE, length(x)))
  }

  tagged <- grepl('^".*"@[A-Za-z0-9-]+$', x)
  tags <- tolower(sub('^.*"@([A-Za-z0-9-]+)$', "\\1", x))
  codes <- tolower(language_codes)

  keep <- !tagged

  keep[tagged] <- vapply(tags[tagged], function(tag) {
    any(tag == codes | startsWith(tag, paste0(codes, "-")))
  }, logical(1))

  keep
}


# Apply a declarative entity graph selection profile.
select_entity_graph <- function(
  triples, id, rules, profile = "entity-wide",
  language_codes = "en"
) {
  x <- graph_triple_table(triples)
  rules <- graph_triple_table(rules)
  root <- graph_root_entity(x, id)

  profile_uri <- paste0("<urn:wikibaser:profile:", profile, ">")

  rule <- function(name) {
    rules$object[
      rules$subject == profile_uri &
        rules$predicate == paste0("<urn:wikibaser:profile:", name, ">")
    ]
  }

  root_predicates <- rule("rootPredicate")
  assertion_mapping <- rule("assertionMapping")
  property_predicates <- rule("propertyPredicate")
  value_predicates <- rule("valuePredicate")

  if (length(assertion_mapping) != 1L ||
    !length(root_predicates) || !length(property_predicates) ||
    !length(value_predicates)) {
    cli::cli_abort("Incomplete graph selection profile.")
  }

  metadata <- x[
    x$subject == root & x$predicate %in% root_predicates,
  ]

  mappings <- x[x$predicate == assertion_mapping, ]

  assertions <- x[
    x$subject == root & x$predicate %in% mappings$object,
  ]

  assertions <- assertions[
    graph_language_filter(assertions$object, language_codes),
  ]

  mappings <- mappings[mappings$object %in% assertions$predicate, ]

  properties <- x[
    x$subject %in% mappings$subject &
      x$predicate %in% property_predicates,
  ]

  values <- x[
    x$subject %in% assertions$object &
      x$predicate %in% value_predicates,
  ]

  metadata <- metadata[
    graph_language_filter(metadata$object, language_codes),
  ]

  properties <- properties[
    graph_language_filter(properties$object, language_codes),
  ]

  values <- values[
    graph_language_filter(values$object, language_codes),
  ]

  unique(c(
    metadata$triple, mappings$triple, assertions$triple,
    properties$triple, values$triple
  ))
}
