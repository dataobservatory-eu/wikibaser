#' Extract multilingual entity terms
#'
#' Extract labels or descriptions from a Wikibase entity in selected
#' languages, preserving the requested language order. Missing terms
#' are represented by `NA_character_` unless they are required.
#'
#' @param entity A list representing a Wikibase entity.
#' @param field Character string specifying the term field, either
#'   `"labels"` or `"descriptions"`.
#' @param languages Character vector of language codes.
#' @param required Logical. If `TRUE`, missing terms raise an error.
#'   Defaults to `FALSE`.
#'
#' @return A character vector named by language code.
#'
#' @importFrom cli cli_abort
#' @importFrom stats setNames
#' @keywords internal
#' @noRd
extract_entity_terms <- function(
  entity, field, languages, required = FALSE
) {
  values <- vapply(languages, function(language) {
    value <- entity[[field]][[language]]$value

    if (is.null(value)) {
      if (required) {
        cli::cli_abort("Missing {field} in language {language}.")
      }
      return(NA_character_)
    }

    value
  }, character(1))

  stats::setNames(values, languages)
}
