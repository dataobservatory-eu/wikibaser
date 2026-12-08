# Create a wide relational projection of an entity copy payload.

#' @keywords internal
#' @noRd
copy_entity_preview <- function(
  payload, source_id, target_id, languages, mode
) {
  result <- list(
    source_id = source_id,
    target_id = if (is.null(target_id)) NA_character_ else target_id
  )

  for (language in languages) {
    label <- payload$labels[[language]]$value
    description <- payload$descriptions[[language]]$value

    result[[paste0("label_", language)]] <-
      if (is.null(label)) NA_character_ else label

    result[[paste0("description_", language)]] <-
      if (is.null(description)) NA_character_ else description

    if (mode %in% c("label_description_alias", "label_description_all")) {
      aliases <- vapply(
        payload$aliases[[language]],
        function(x) x$value,
        FUN.VALUE = character(1)
      )

      aliases <- aliases[!is.na(aliases) & nzchar(trimws(aliases))]

      result[[paste0("alias_", language)]] <-
        if (length(aliases)) {
          paste(aliases, collapse = " | ")
        } else {
          NA_character_
        }
    }
  }

  tibble::as_tibble(result)
}
