# Test fixture ------------------------------------------------------------

entity <- list(
  id = "P32",
  type = "property",
  datatype = "string",
  labels = list(
    en = list(language = "en", value = "title"),
    nl = list(language = "nl", value = "titel"),
    hu = list(language = "hu", value = "cím")
  ),
  descriptions = list(
    en = list(language = "en", value = "name of a work"),
    nl = list(language = "nl", value = "naam van een werk")
  )
)


# Label extraction --------------------------------------------------------

test_that("labels are extracted by language", {
  expect_identical(
    extract_entity_terms(entity, "labels", c("en", "nl")),
    c(en = "title", nl = "titel")
  )
})

test_that("a single language is supported", {
  expect_identical(
    extract_entity_terms(entity, "labels", "en"),
    c(en = "title")
  )
})

test_that("requested language order is preserved", {
  expect_identical(
    extract_entity_terms(entity, "labels", c("nl", "en", "hu")),
    c(nl = "titel", en = "title", hu = "cím")
  )
})


# Description extraction --------------------------------------------------

test_that("descriptions are extracted by language", {
  expect_identical(
    extract_entity_terms(entity, "descriptions", c("en", "nl")),
    c(en = "name of a work", nl = "naam van een werk")
  )
})


# Optional terms ----------------------------------------------------------

test_that("missing optional labels are represented by NA", {
  expect_identical(
    extract_entity_terms(entity, "labels", c("en", "sk")),
    c(en = "title", sk = NA_character_)
  )
})

test_that("missing optional descriptions are represented by NA", {
  expect_identical(
    extract_entity_terms(entity, "descriptions", c("en", "hu")),
    c(en = "name of a work", hu = NA_character_)
  )
})

test_that("all requested terms may be missing", {
  expect_identical(
    extract_entity_terms(entity, "descriptions", c("hu", "sk")),
    c(hu = NA_character_, sk = NA_character_)
  )
})

test_that("an absent term field is supported", {
  incomplete <- entity
  incomplete$descriptions <- NULL

  expect_identical(
    extract_entity_terms(incomplete, "descriptions", c("en", "nl")),
    c(en = NA_character_, nl = NA_character_)
  )
})

test_that("an empty term field is supported", {
  incomplete <- entity
  incomplete$descriptions <- list()

  expect_identical(
    extract_entity_terms(incomplete, "descriptions", "en"),
    c(en = NA_character_)
  )
})


# Required terms ----------------------------------------------------------

test_that("required terms are returned when available", {
  expect_identical(
    extract_entity_terms(
      entity, "labels", c("en", "nl"),
      required = TRUE
    ),
    c(en = "title", nl = "titel")
  )
})

test_that("missing required labels raise an error", {
  expect_error(
    extract_entity_terms(
      entity, "labels", c("en", "sk"),
      required = TRUE
    ),
    "Missing labels in language sk",
    class = "rlang_error"
  )
})

test_that("missing required descriptions raise an error", {
  expect_error(
    extract_entity_terms(
      entity, "descriptions", "hu",
      required = TRUE
    ),
    "Missing descriptions in language hu",
    class = "rlang_error"
  )
})

test_that("an absent required term field raises an error", {
  incomplete <- entity
  incomplete$labels <- NULL

  expect_error(
    extract_entity_terms(
      incomplete, "labels", "en",
      required = TRUE
    ),
    "Missing labels in language en",
    class = "rlang_error"
  )
})


# Unicode preservation ----------------------------------------------------

test_that("Unicode terms are preserved", {
  expect_identical(
    extract_entity_terms(entity, "labels", "hu"),
    c(hu = "cím")
  )
})


# Entity integrity --------------------------------------------------------

test_that("term extraction does not modify the entity", {
  original <- entity

  extract_entity_terms(entity, "labels", c("en", "nl"))
  extract_entity_terms(entity, "descriptions", c("en", "hu"))

  expect_identical(entity, original)
})
