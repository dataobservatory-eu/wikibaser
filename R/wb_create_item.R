#' Create a Wikibase item
#'
#' Prepares or creates a Wikibase item with multilingual
#' labels, descriptions and aliases.
#'
#' @inheritParams wb_create_entity
#'
#' @details
#' Item creation establishes an entity with linguistic metadata.
#' It does not create semantic statements or establish
#' equivalence with entities in other repositories.
#'
#' @return For JSON output, a character string of class `json`.
#'   For Wikibase output, a list containing the created item.
#'
#' @seealso [wb_create_entity()], [wb_create_statement()]
#' @export
#'
#' @examples
#' # Prepare an item without authentication or API requests
#' wb_create_item(
#'   labels = c(en = "Shocking Blue", nl = "Shocking Blue"),
#'   descriptions = c(
#'     en = "Dutch rock band",
#'     nl = "Nederlandse rockband"
#'   ),
#'   target = "json"
#' )
wb_create_item <- function(
  session = NULL,
  labels,
  descriptions = NULL,
  aliases = NULL,
  target = c("json", "wikibase"),
  path = NULL
) {
  wb_create_entity(
    session = session,
    type = "item",
    labels = labels,
    descriptions = descriptions,
    aliases = aliases,
    target = match.arg(target),
    path = path
  )
}
