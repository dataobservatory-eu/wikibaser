#' Serialise an entity copy payload
#'
#' Converts a nested entity data payload to JSON without creating
#' or modifying an entity in a Wikibase repository.
#'
#' @param payload A nested list containing selected entity data.
#' @param path An optional output filename.
#'
#' @returns A character string of class `json`.
#' @keywords internal
#' @noRd
copy_entity_json <- function(payload, path = NULL) {
  if (!length(payload)) {
    payload <- structure(list(), names = character())
  }
  
  result <- jsonlite::toJSON(
    payload, auto_unbox = TRUE, pretty = TRUE
  )
  
  if (!is.null(path)) {
    writeLines(
      enc2utf8(as.character(result)),
      con = path, useBytes = TRUE
    )
  }
  
  result
}