#' Validate entity identifier syntax
#'
#' Validates the syntax of real and simulated entity identifiers.
#'
#' @param id A character scalar containing an entity identifier.
#' @param target Output destination, either `"json"` or `"wikibase"`.
#'
#' @return An uppercase identifier, invisibly.
#' @keywords internal
#' @noRd
validate_identifier_syntax <- function(
  id,
  target = c("json", "wikibase")
) {
  target <- match.arg(target)

  pattern <- if (target == "json") {
    "^[PQRS][1-9][0-9]*$"
  } else {
    "^[PQ][1-9][0-9]*$"
  }

  if (!is.character(id) || length(id) != 1L ||
    is.na(id) || !grepl(pattern, toupper(id))) {
    abort_argument(
      "id",
      paste0(
        "Invalid entity identifier syntax for ", target, " output."
      )
    )
  }

  invisible(toupper(id))
}
