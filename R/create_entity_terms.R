#' Prepare multilingual Wikibase entity terms
#'
#' Converts a named character vector of labels or descriptions into
#' the nested language-value representation required by the Wikibase
#' API.
#'
#' @param x A non-empty character vector named by language codes.
#'   Language codes must be unique and non-empty. Neither names nor
#'   values may contain missing or blank entries.
#' @param argument A character scalar identifying the argument to
#'   report in validation errors.
#'
#' @return A named list of lists, each containing a `language` and
#'   a `value` element.
#'
#' @seealso [wb_create_entity()]
#' @noRd
create_entity_terms <- function(x, argument) {
  if (!is.character(x) || !length(x) ||
      is.null(names(x)) || anyNA(names(x)) ||
      any(!nzchar(trimws(names(x)))) ||
      anyDuplicated(names(x)) ||
      anyNA(x) || any(!nzchar(trimws(x)))) {
    abort_argument(
      argument,
      "Expected a non-empty character vector named by language."
    )
  }
  
  result <- lapply(seq_along(x), function(i) {
    list(language = names(x)[i], value = unname(x[i]))
  })
  
  names(result) <- names(x)
  result
}