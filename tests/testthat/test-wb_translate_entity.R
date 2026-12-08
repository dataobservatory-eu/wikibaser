# Entity identifier validation --------------------------------------------

test_that("invalid entity identifiers are rejected", {
  invalid_ids <- list(
    NULL, NA_character_, "", "P0", "Q01",
    "P", "Q", "R1", "S1", "invalid", 32,
    c("P1", "P2")
  )
  
  for (id in invalid_ids) {
    expect_error(
      wb_translate_entity(
        entity_id = id,
        language = "nl",
        label = "titel"
      )
    )
  }
})


# Language validation -----------------------------------------------------

test_that("invalid language arguments are rejected", {
  invalid_languages <- list(
    NULL, NA_character_, "", " ", 1, c("en", "nl")
  )
  
  for (language in invalid_languages) {
    expect_error(
      wb_translate_entity(
        entity_id = "P32",
        language = language,
        label = "titel"
      ),
      "language"
    )
  }
})


# Label validation --------------------------------------------------------

test_that("invalid labels are rejected", {
  invalid_labels <- list(
    NA_character_, "", " ", 1, character(),
    c("titel", "naam")
  )
  
  for (label in invalid_labels) {
    expect_error(
      wb_translate_entity(
        entity_id = "P32",
        language = "nl",
        label = label
      ),
      "label"
    )
  }
})


# Description validation --------------------------------------------------

test_that("invalid descriptions are rejected", {
  invalid_descriptions <- list(
    NA_character_, "", " ", 1, character(),
    c("first description", "second description")
  )
  
  for (description in invalid_descriptions) {
    expect_error(
      wb_translate_entity(
        entity_id = "P32",
        language = "nl",
        description = description
      ),
      "description"
    )
  }
})


# Alias validation --------------------------------------------------------

test_that("invalid aliases are rejected", {
  invalid_aliases <- list(
    NA_character_, "", " ", 1, character(),
    c("titel", NA_character_),
    c("titel", ""),
    "titel|naam"
  )
  
  for (aliases in invalid_aliases) {
    expect_error(
      wb_translate_entity(
        entity_id = "P32",
        language = "nl",
        aliases = aliases
      ),
      "aliases"
    )
  }
})


# Missing metadata --------------------------------------------------------

test_that("at least one linguistic metadata field is required", {
  expect_error(
    wb_translate_entity(
      entity_id = "P32",
      language = "nl"
    ),
    "No translated metadata was supplied"
  )
})


# Session validation ------------------------------------------------------

test_that("live translation requires an authenticated session", {
  invalid_sessions <- list(NULL, list(), "session")
  
  for (session in invalid_sessions) {
    expect_error(
      wb_translate_entity(
        session = session,
        entity_id = "P32",
        language = "nl",
        label = "titel",
        target = "wikibase"
      ),
      "session"
    )
  }
})


# Output target validation ------------------------------------------------

test_that("unsupported output targets are rejected", {
  expect_error(
    wb_translate_entity(
      entity_id = "P32",
      language = "nl",
      label = "titel",
      target = "csv"
    )
  )
})


# Output path validation --------------------------------------------------

test_that("invalid output paths are rejected", {
  invalid_paths <- list(
    NA_character_, "", " ", 1,
    character(), c("first.json", "second.json")
  )
  
  for (path in invalid_paths) {
    expect_error(
      wb_translate_entity(
        entity_id = "P32",
        language = "nl",
        label = "titel",
        path = path
      ),
      "path"
    )
  }
})

test_that("live translation does not accept an output path", {
  session <- structure(
    list(),
    class = c("wikibase_session", "list")
  )
  
  expect_error(
    wb_translate_entity(
      session = session,
      entity_id = "P32",
      language = "nl",
      label = "titel",
      target = "wikibase",
      path = "translation.json"
    ),
    "path"
  )
})
