
copy_entity_json_fixture <- function() {
  list(
    datatype = "string",
    labels = list(
      en = list(language = "en", value = "example property"),
      hu = list(language = "hu", value = "példatulajdonság")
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
    )
  )
}


test_that("copy_entity_json returns valid JSON", {
  result <- copy_entity_json(copy_entity_json_fixture())
  
  expect_s3_class(result, "json")
  expect_type(result, "character")
  expect_length(result, 1L)
  expect_true(jsonlite::validate(result))
})


test_that("copy_entity_json preserves the nested payload", {
  payload <- copy_entity_json_fixture()
  result <- copy_entity_json(payload)
  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)
  
  expect_identical(parsed, payload)
})


test_that("copy_entity_json preserves scalar property datatypes", {
  result <- copy_entity_json(list(datatype = "wikibase-item"))
  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)
  
  expect_identical(parsed$datatype, "wikibase-item")
})


test_that("copy_entity_json preserves alias arrays", {
  payload <- copy_entity_json_fixture()
  result <- copy_entity_json(payload)
  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)
  
  expect_length(parsed$aliases$en, 2L)
  expect_length(parsed$aliases$hu, 1L)
  expect_null(names(parsed$aliases$en))
  expect_null(names(parsed$aliases$hu))
  
  expect_identical(parsed$aliases, payload$aliases)
})


test_that("copy_entity_json preserves multilingual characters", {
  payload <- copy_entity_json_fixture()
  result <- copy_entity_json(payload)
  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)
  
  expect_identical(parsed$labels$hu$value, "példatulajdonság")
  expect_identical(parsed$descriptions$hu$value, "Egy példa tulajdonság")
  expect_identical(parsed$aliases$hu[[1]]$value, "példa")
})


test_that("copy_entity_json serialises an empty payload as an object", {
  result <- copy_entity_json(list())
  
  expect_s3_class(result, "json")
  expect_true(jsonlite::validate(result))
  expect_identical(trimws(as.character(result)), "{}")
})


test_that("copy_entity_json writes JSON to the requested file", {
  payload <- copy_entity_json_fixture()
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  
  result <- copy_entity_json(payload, path = path)
  
  expect_true(file.exists(path))
  expect_s3_class(result, "json")
  
  written <- paste(readLines(path, encoding = "UTF-8"), collapse = "\n")
  expect_true(jsonlite::validate(written))
  expect_identical(written, as.character(result))
  
  parsed <- jsonlite::fromJSON(written, simplifyVector = FALSE)
  expect_identical(parsed, payload)
})
