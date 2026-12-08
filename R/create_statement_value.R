#' Encode a Wikibase statement value
#'
#' Encodes a scalar character value as JSON for a supported
#' Wikibase datatype. Structured datatypes are not supported.
#'
#' @param value A non-empty character scalar.
#' @param datatype A Wikibase datatype: `"string"`, `"external-id"`,
#'   `"url"` or `"commonsMedia"`.
#'
#' @return A JSON-encoded character scalar.
#' @keywords internal
#' @noRd

create_statement_value <- function(value, datatype) {
  supported <- c("string", "external-id", "url", "commonsMedia")

  if (!is.character(datatype) || length(datatype) != 1L ||
    is.na(datatype) || !datatype %in% supported) {
    cli::cli_abort(
      c(
        "Unsupported statement datatype: {datatype}.",
        "i" = "Supported datatypes: {supported}."
      ),
      class = "wikibaser_unsupported_datatype"
    )
  }

  if (!is.character(value) || length(value) != 1L ||
    is.na(value) || !nzchar(trimws(value))) {
    abort_argument("value", "Expected a non-empty character string.")
  }

  jsonlite::toJSON(value, auto_unbox = TRUE)
}
