test_that("create_entity_terms converts a single language", {
  result <- create_entity_terms(
    c(en = "instance of"),
    argument = "labels"
  )
  
  expect_identical(
    result,
    list(
      en = list(language = "en", value = "instance of")
    )
  )
})

test_that("create_entity_terms converts multilingual terms", {
  result <- create_entity_terms(
    c(en = "instance of", nl = "instantie van"),
    argument = "labels"
  )
  
  expect_identical(
    result,
    list(
      en = list(language = "en", value = "instance of"),
      nl = list(language = "nl", value = "instantie van")
    )
  )
})

test_that("create_entity_terms preserves Unicode characters", {
  result <- create_entity_terms(
    c(hu = "ekvivalens tulajdonság"),
    argument = "labels"
  )
  
  expect_identical(
    result$hu$value,
    "ekvivalens tulajdonság"
  )
})

test_that("create_entity_terms preserves language order", {
  result <- create_entity_terms(
    c(nl = "titel", en = "title", hu = "cím"),
    argument = "labels"
  )
  
  expect_identical(names(result), c("nl", "en", "hu"))
})

test_that("create_entity_terms rejects invalid input types", {
  expect_error(create_entity_terms(NULL, "labels"))
  expect_error(create_entity_terms(1, "labels"))
  expect_error(create_entity_terms(list(en = "title"), "labels"))
  expect_error(create_entity_terms(character(0), "labels"))
})

test_that("create_entity_terms rejects invalid language names", {
  expect_error(
    create_entity_terms("title", "labels")
  )
  
  expect_error(
    create_entity_terms(setNames("title", ""), "labels")
  )
  
  expect_error(
    create_entity_terms(setNames("title", " "), "labels")
  )
  
  expect_error(
    create_entity_terms(
      setNames("title", NA_character_),
      "labels"
    )
  )
  
  expect_error(
    create_entity_terms(
      c(en = "title", en = "name"),
      "labels"
    )
  )
})

test_that("create_entity_terms rejects missing and blank values", {
  expect_error(
    create_entity_terms(c(en = NA_character_), "labels")
  )
  
  expect_error(
    create_entity_terms(c(en = ""), "labels")
  )
  
  expect_error(
    create_entity_terms(c(en = " "), "labels")
  )
  
  expect_error(
    create_entity_terms(
      c(en = "title", nl = NA_character_),
      "labels"
    )
  )
})

test_that("create_entity_terms also accepts descriptions", {
  result <- create_entity_terms(
    c(
      en = "class of which the subject is an instance",
      nl = "klasse waarvan het onderwerp een instantie is"
    ),
    argument = "descriptions"
  )
  
  expect_identical(
    result$nl,
    list(
      language = "nl",
      value = "klasse waarvan het onderwerp een instantie is"
    )
  )
})
