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

# Property creation payload ----------------------------------------

test_that("wb_copy_entity prepares a property creation JSON payload", {
  source_path <- system.file(
    "extdata", "wikidata-cache", package = "wikibaser",
    mustWork = TRUE
  )
  
  source <- wb_get_entity("P31", path = source_path)
  languages <- c("en", "hu", "nl")
  
  result <- wb_copy_entity(
    source_id = "P31", further_languages = c("hu", "nl"),
    mode = "label_description_alias", target = "json",
    source_path = source_path
  )
  
  expect_s3_class(result, "json")
  expect_true(jsonlite::validate(result))
  
  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)
  
  expected <- list(
    labels = source$labels[languages],
    descriptions = source$descriptions[languages],
    aliases = source$aliases[languages],
    datatype = "wikibase-item"
  )
  
  expect_identical(parsed, expected)
})

# Property update payload ---------------------------------------

test_that("wb_copy_entity omits datatype for property updates", {
  source_path <- system.file(
    "extdata", "wikidata-cache", package = "wikibaser",
    mustWork = TRUE
  )
  
  source <- wb_get_entity("P31", path = source_path)
  languages <- c("en", "hu", "nl")
  
  result <- wb_copy_entity(
    source_id = "P31", target_id = "P7",
    further_languages = c("hu", "nl"),
    mode = "label_description_alias", target = "json",
    source_path = source_path
  )
  
  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)
  
  expected <- list(
    labels = source$labels[languages],
    descriptions = source$descriptions[languages],
    aliases = source$aliases[languages]
  )
  
  expect_identical(parsed, expected)
})

# Metadata mode and language selection -------------------------

test_that("wb_copy_entity selects JSON metadata and languages", {
  source_path <- system.file(
    "extdata", "wikidata-cache", package = "wikibaser",
    mustWork = TRUE
  )
  
  result <- wb_copy_entity(
    source_id = "P31", default_language = "hu",
    further_languages = c("en", "hu", "fi"),
    mode = "label_description", target = "json",
    source_path = source_path
  )
  
  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)
  
  expect_named(parsed, c("labels", "descriptions", "datatype"))
  expect_named(parsed$labels, c("hu", "en"))
  expect_named(parsed$descriptions, c("hu", "en"))
  
  expect_identical(parsed$labels$en$value, "instance of")
  expect_identical(
    parsed$labels$hu$value, "osztály, amelynek példánya"
  )
})