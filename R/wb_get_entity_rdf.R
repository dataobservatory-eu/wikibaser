#' Retrieve Wikibase entity RDF
#'
#' Retrieves the RDF representation of a Wikibase entity in
#' N-Triples format and returns its serialised RDF statements.
#'
#' @inheritParams wb_get_entity_data
#'
#' @details
#' The original N-Triples file is retrieved using
#' [wb_get_entity_data()]. Empty lines and comment lines are
#' excluded from the returned vector, and duplicate statements
#' are removed.
#'
#' No semantic filtering, RDF parsing or inference is performed.
#' Statement ranks, qualifiers, references and other RDF
#' statements are retained.
#'
#' @returns A character vector of unique N-Triples statements.
#' @seealso [wb_get_entity_data()], [wb_get_entity()]
#' @export
#'
#' @examples
#' \donttest{
#' triples <- wb_get_entity_rdf("Q42")
#' head(triples)
#' length(triples)
#' }
wb_get_entity_rdf <- function(
  id,
  session = NULL,
  url = NULL,
  path = tempdir()
) {
  file <- wb_get_entity_data(
    id = id,
    session = session,
    url = url,
    format = "nt",
    path = path
  )

  triples <- readLines(file, encoding = "UTF-8", warn = FALSE)
  triples <- triples[!grepl("^\\s*(#|$)", triples)]

  unique(triples)
}
