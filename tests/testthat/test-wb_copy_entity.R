copy_entity_fixture <- function() {
  list(
    id = "P999",
    type = "property",
    datatype = "string",
    labels = list(
      en = list(language = "en", value = "example property"),
      hu = list(language = "hu", value = "példatulajdonság"),
      de = list(language = "de", value = "Beispieleigenschaft")
    ),
    descriptions = list(
      en = list(language = "en", value = "An example property"),
      hu = list(language = "hu", value = "Egy példa tulajdonság")
    ),
    aliases = list(
      en = list(
        list(language = "en", value = "example"),
        list(language = "en", value = "test property")
      ),
      hu = list(
        list(language = "hu", value = "példa")
      )
    ),
    claims = list()
  )
}