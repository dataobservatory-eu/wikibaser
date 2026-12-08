#' Prepare multilingual Wikibase entity terms
#'
#' Converts labels, descriptions or aliases into the nested
#' language-value representation required by the Wikibase API.
#'
#' @param x A non-empty character vector named by language codes,
#'   or, for aliases, a named list of character vectors.
#'   Language codes must be unique and non-empty. Neither names
#'   nor values may contain missing or blank entries.
#' @param argument A character scalar identifying the argument
#'   to report in validation errors and distinguishing aliases
#'   from single-valued terms.
#'
#' @return A named list of language-value pairs or, for aliases,
#'   a named list of arrays of language-value pairs.
#'
#' @seealso [wb_create_entity()]
#' @noRd
create_entity_terms <- function(x, argument) {
  aliases <- identical(argument, "aliases")

  if (!length(x) || is.null(names(x)) ||
    anyNA(names(x)) || any(!nzchar(trimws(names(x)))) ||
    anyDuplicated(names(x)) ||
    (aliases && !is.list(x)) ||
    (!aliases && !is.character(x))) {
    abort_argument(
      argument,
      if (aliases) {
        "Expected a non-empty list named by language."
      } else {
        "Expected a non-empty character vector named by language."
      }
    )
  }

  result <- lapply(seq_along(x), function(i) {
    values <- x[[i]]
    language <- names(x)[i]

    if (!is.character(values) || !length(values) ||
      anyNA(values) || any(!nzchar(trimws(values)))) {
      abort_argument(
        argument,
        if (aliases) {
          "Expected non-empty character vectors of aliases."
        } else {
          "Expected a non-empty character vector named by language."
        }
      )
    }

    terms <- lapply(unname(values), function(value) {
      list(language = language, value = value)
    })

    if (aliases) terms else terms[[1L]]
  })

  names(result) <- names(x)
  result
}
