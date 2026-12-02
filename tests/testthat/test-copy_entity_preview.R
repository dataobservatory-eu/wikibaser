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

test_that("copy_entity_preview returns a wide relational projection", {
  entity <- copy_entity_fixture()
  languages <- c("en", "hu", "nl")
  mode <- "label_description_alias"
  
  payload <- copy_entity_terms(
    entity, languages = languages, mode = mode
  )
  payload$datatype <- entity$datatype
  
  result <- copy_entity_preview(
    payload = payload, source_id = "P999", target_id = "P7",
    languages = languages, mode = mode
  )
  
  expected <- tibble::tibble(
    source_id = "P999",
    target_id = "P7",
    label_en = "example property",
    description_en = "An example property",
    alias_en = "example | test property",
    label_hu = "példatulajdonság",
    description_hu = "Egy példa tulajdonság",
    alias_hu = "példa",
    label_nl = NA_character_,
    description_nl = NA_character_,
    alias_nl = NA_character_
  )
  
  expect_identical(result, expected)
})