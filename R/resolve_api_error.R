#' Resolve Wikibase API error messages
#'
#' @param error An error object returned by the Wikibase Action API.
#' @return A named character vector of diagnostic messages.
#' @keywords internal
#' @noRd
resolve_api_error <- function(error) {
  code <- if (is.null(error$code)) "unknown" else error$code

  info <- if (is.null(error$info)) {
    "No explanatory message returned by the API."
  } else {
    error$info
  }

  details <- vapply(
    error$messages,
    function(x) {
      parameters <- unlist(x$parameters, use.names = FALSE)

      if (identical(x$name, "wikibase-validator-label-conflict") &&
        length(parameters) == 3L) {
        pid <- sub(
          "^\\[\\[Property:(P[0-9]+)\\|.*\\]\\]$",
          "\\1",
          parameters[3]
        )

        return(sprintf(
          'Label "%s" already exists in language "%s" on property %s.',
          parameters[1], parameters[2], pid
        ))
      }

      paste(c(x$name, parameters), collapse = ": ")
    },
    character(1)
  )

  c(
    "x" = paste("API error code:", code),
    "i" = info,
    stats::setNames(details, rep("i", length(details)))
  )
}
