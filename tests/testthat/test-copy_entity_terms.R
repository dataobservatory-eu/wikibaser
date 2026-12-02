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

test_that("copy_entity_terms selects labels and descriptions", {
  entity <- copy_entity_fixture()
  
  result <- copy_entity_terms(
    entity, languages = c("en", "hu"),
    mode = "label_description"
  )
  
  expect_named(result, c("labels", "descriptions"))
  expect_named(result$labels, c("en", "hu"))
  expect_named(result$descriptions, c("en", "hu"))
  
  expect_identical(result$labels$en, entity$labels$en)
  expect_identical(result$labels$hu, entity$labels$hu)
  expect_identical(result$descriptions$en, entity$descriptions$en)
  
  expect_null(result$aliases)
  expect_null(result$datatype)
  expect_null(result$claims)
})


test_that("copy_entity_terms preserves nested aliases", {
  entity <- copy_entity_fixture()
  
  result <- copy_entity_terms(
    entity, languages = c("en", "hu"),
    mode = "label_description_alias"
  )
  
  expect_named(result, c("labels", "descriptions", "aliases"))
  expect_identical(result$aliases, entity$aliases)
  expect_length(result$aliases$en, 2L)
  expect_length(result$aliases$hu, 1L)
  
  expect_identical(
    result$aliases$en[[2]]$value,
    "test property"
  )
})


test_that("copy_entity_terms excludes unrequested languages", {
  entity <- copy_entity_fixture()
  
  result <- copy_entity_terms(
    entity, languages = "en",
    mode = "label_description_alias"
  )
  
  expect_named(result$labels, "en")
  expect_named(result$descriptions, "en")
  expect_named(result$aliases, "en")
})


test_that("copy_entity_terms omits unavailable languages", {
  entity <- copy_entity_fixture()
  
  result <- copy_entity_terms(
    entity, languages = c("en", "nl"),
    mode = "label_description_alias"
  )
  
  expect_named(result$labels, "en")
  expect_named(result$descriptions, "en")
  expect_named(result$aliases, "en")
})


test_that("copy_entity_terms preserves requested language order", {
  entity <- copy_entity_fixture()
  
  result <- copy_entity_terms(
    entity, languages = c("hu", "en"),
    mode = "label_description_alias"
  )
  
  expect_named(result$labels, c("hu", "en"))
  expect_named(result$descriptions, c("hu", "en"))
  expect_named(result$aliases, c("hu", "en"))
})


test_that("copy_entity_terms handles empty metadata", {
  result <- copy_entity_terms(
    list(), languages = c("en", "hu"),
    mode = "label_description_alias"
  )
  
  expect_identical(result, list())
})


test_that("copy_entity_terms handles unmatched languages", {
  result <- copy_entity_terms(
    copy_entity_fixture(), languages = "nl",
    mode = "label_description_alias"
  )
  
  expect_identical(result, list())
})


test_that("wb_copy_entity defaults to a descriptive CSV preview", {
  entity <- copy_entity_fixture()
  
  testthat::local_mocked_bindings(
    wb_get_entity = function(id, ...) entity
  )
  
  result <- wb_copy_entity("P999")
  
  expected <- tibble::tibble(
    source_id = "P999",
    target_id = NA_character_,
    label_en = "example property",
    description_en = "An example property"
  )
  
  expect_identical(result, expected)
})


test_that("wb_copy_entity returns multilingual previews", {
  entity <- copy_entity_fixture()
  
  testthat::local_mocked_bindings(
    wb_get_entity = function(id, ...) entity
  )
  
  result <- wb_copy_entity(
    "P999", target_id = "P7",
    further_languages = c("hu", "nl"),
    mode = "label_description_alias"
  )
  
  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 1L)
  expect_equal(ncol(result), 11L)
  
  expect_identical(result$source_id, "P999")
  expect_identical(result$target_id, "P7")
  expect_identical(result$label_hu, "példatulajdonság")
  expect_identical(result$alias_en, "example | test property")
  expect_identical(result$label_nl, NA_character_)
  
  expect_false("datatype" %in% names(result))
})


test_that("wb_copy_entity removes duplicate language codes", {
  entity <- copy_entity_fixture()
  
  testthat::local_mocked_bindings(
    wb_get_entity = function(id, ...) entity
  )
  
  result <- wb_copy_entity(
    "P999", default_language = "hu",
    further_languages = c("en", "hu", "en")
  )
  
  expect_named(
    result,
    c("source_id", "target_id", "label_hu", "description_hu",
      "label_en", "description_en")
  )
})


test_that("wb_copy_entity writes a UTF-8 CSV file", {
  entity <- copy_entity_fixture()
  
  testthat::local_mocked_bindings(
    wb_get_entity = function(id, ...) entity
  )
  
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  
  result <- wb_copy_entity(
    "P999", further_languages = c("hu", "nl"),
    mode = "label_description_alias",
    target = "csv", path = path
  )
  
  expect_true(file.exists(path))
  
  imported <- utils::read.csv(
    path, fileEncoding = "UTF-8",
    colClasses = "character", na.strings = "",
    check.names = FALSE
  )
  
  expect_identical(tibble::as_tibble(imported), result)
})


test_that("wb_copy_entity reads original local JSON files", {
  source_path <- system.file(
    "extdata", "wikidata-cache",
    package = "wikibaser", mustWork = TRUE
  )
  
  result <- wb_copy_entity(
    "Q42", default_language = "mul",
    further_languages = "az",
    source_path = source_path
  )
  
  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 1L)
  expect_identical(result$source_id, "Q42")
  expect_identical(result$target_id, NA_character_)
  expect_identical(result$label_mul, "Douglas Adams")
  expect_identical(result$label_az, "Duqlas Adams")
})


test_that("wb_copy_entity reads cached entities", {
  cache <- wb_entity_cache(
    path = system.file(
      "extdata", "wikidata-cache",
      package = "wikibaser", mustWork = TRUE
    ),
    max_age_hours = Inf
  )
  
  result <- wb_copy_entity(
    "Q42", default_language = "mul",
    source_cache = cache
  )
  
  expect_identical(result$label_mul, "Douglas Adams")
})


test_that("wb_copy_entity forwards source retrieval arguments", {
  entity <- copy_entity_fixture()
  source_url <- "https://example.org/w/api.php"
  
  testthat::local_mocked_bindings(
    wb_get_entity = function(id, session, url, cache, path) {
      expect_identical(id, "P999")
      expect_identical(url, source_url)
      expect_null(session)
      expect_null(cache)
      expect_null(path)
      
      entity
    }
  )
  
  result <- wb_copy_entity("P999", source_url = source_url)
  
  expect_identical(result$source_id, "P999")
})


test_that("wb_copy_entity rejects unexpected entity types", {
  entity <- copy_entity_fixture()
  entity$type <- "item"
  
  testthat::local_mocked_bindings(
    wb_get_entity = function(id, ...) entity
  )
  
  expect_error(
    wb_copy_entity("P999"),
    "unexpected entity type"
  )
})


test_that("wb_copy_entity rejects invalid source identifiers", {
  invalid_ids <- list(
    "", NA_character_, NULL, 42,
    "P0", "Q0", "L0", "P01", "p31",
    "invalid", c("P31", "P279")
  )
  
  for (id in invalid_ids) {
    expect_error(
      wb_copy_entity(id),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("wb_copy_entity rejects invalid target identifiers", {
  invalid_ids <- list(
    "", NA_character_, 42, "P0",
    "P01", "p31", c("P31", "P279")
  )
  
  for (id in invalid_ids) {
    expect_error(
      wb_copy_entity("P999", target_id = id),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("wb_copy_entity rejects incompatible entity identifiers", {
  expect_error(
    wb_copy_entity("P999", target_id = "Q42"),
    class = "wikibaser_argument_error"
  )
  
  expect_error(
    wb_copy_entity("Q42", target_id = "P999"),
    class = "wikibaser_argument_error"
  )
})


test_that("wb_copy_entity rejects invalid default languages", {
  invalid_languages <- list(
    "", " ", NA_character_, NULL,
    42, TRUE, c("en", "hu")
  )
  
  for (language in invalid_languages) {
    expect_error(
      wb_copy_entity("P999", default_language = language),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("wb_copy_entity rejects invalid further languages", {
  invalid_languages <- list(
    "", " ", NA_character_, 42,
    TRUE, c("en", NA_character_), c("en", ""),
    list("en", "hu")
  )
  
  for (languages in invalid_languages) {
    expect_error(
      wb_copy_entity("P999", further_languages = languages),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("wb_copy_entity rejects invalid output paths", {
  invalid_paths <- list(
    "", " ", NA_character_, 42,
    c("first.csv", "second.csv")
  )
  
  for (path in invalid_paths) {
    expect_error(
      wb_copy_entity("P999", path = path),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("wb_copy_entity rejects invalid modes and destinations", {
  expect_error(wb_copy_entity("P999", mode = "invalid"))
  expect_error(wb_copy_entity("P999", target = "invalid"))
})

test_that("wb_copy_entity rejects unsupported functionality", {
  testthat::local_mocked_bindings(
    wb_get_entity = function(...) {
      stop("Unexpected entity retrieval")
    }
  )
  
  expect_error(
    wb_copy_entity("L1"),
    "Lexeme copying is not yet implemented"
  )
  
  expect_error(
    wb_copy_entity("P999", target = "json"),
    "destination is not yet implemented"
  )
  
  expect_error(
    wb_copy_entity("P999", target = "wikibase"),
    "destination is not yet implemented"
  )
  
  expect_error(
    wb_copy_entity("P999", mode = "label_description_pids"),
    "Statement copying is not yet implemented"
  )
  
  expect_error(
    wb_copy_entity("P999", mode = "label_description_all"),
    "Statement copying is not yet implemented"
  )
  
  expect_error(
    wb_copy_entity("P999", pids = "P31"),
    "Statement selection and mapping are not yet implemented"
  )
  
  expect_error(
    wb_copy_entity("P999", mapping = list(P31 = "P7")),
    "Statement selection and mapping are not yet implemented"
  )
})