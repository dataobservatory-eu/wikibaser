# Entity identifier validation --------------------------------------------

test_that("invalid entity identifiers are rejected", {
  invalid_ids <- list(
    NULL, NA_character_, "", "P0", "Q01",
    "P", "Q", "R1", "S1", "invalid", 32,
    character(), c("P1", "P2")
  )

  for (id in invalid_ids) {
    expect_error(
      wb_translate_entity(
        entity_id = id,
        language = "nl",
        label = "titel"
      ),
      class = "wikibaser_argument_error"
    )
  }
})


# Language validation -----------------------------------------------------

test_that("invalid language arguments are rejected", {
  invalid_languages <- list(
    NULL, NA_character_, "", " ", 1,
    character(), c("en", "nl")
  )

  for (language in invalid_languages) {
    expect_error(
      wb_translate_entity(
        entity_id = "P32",
        language = language,
        label = "titel"
      ),
      class = "wikibaser_argument_error"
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
      class = "wikibaser_argument_error"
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
      class = "wikibaser_argument_error"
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
      class = "wikibaser_argument_error"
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
      class = "wikibaser_argument_error"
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
      class = "wikibaser_argument_error"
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
    class = "wikibaser_argument_error"
  )
})


# Label translation -------------------------------------------------------

test_that("a label can be translated independently", {
  result <- wb_translate_entity(
    entity_id = "P32",
    language = "nl",
    label = "titel",
    target = "json"
  )

  payload <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expect_named(payload, "label")
  expect_identical(payload$label$action, "wbsetlabel")
  expect_identical(payload$label$id, "P32")
  expect_identical(payload$label$language, "nl")
  expect_identical(payload$label$value, "titel")
})


# Description translation -------------------------------------------------

test_that("a description can be translated independently", {
  result <- wb_translate_entity(
    entity_id = "P32",
    language = "nl",
    description = "gepubliceerde naam van een werk",
    target = "json"
  )

  payload <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expect_named(payload, "description")
  expect_identical(payload$description$action, "wbsetdescription")
  expect_identical(payload$description$id, "P32")
  expect_identical(payload$description$language, "nl")
  expect_identical(
    payload$description$value,
    "gepubliceerde naam van een werk"
  )
})


# Alias translation -------------------------------------------------------

test_that("aliases can be translated independently", {
  result <- wb_translate_entity(
    entity_id = "P32",
    language = "nl",
    aliases = c("titel", "naam"),
    target = "json"
  )

  payload <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expect_named(payload, "aliases")
  expect_identical(payload$aliases$action, "wbsetaliases")
  expect_identical(payload$aliases$id, "P32")
  expect_identical(payload$aliases$language, "nl")
  expect_identical(payload$aliases$set, "titel|naam")
})

test_that("duplicate aliases are removed", {
  result <- wb_translate_entity(
    entity_id = "P32",
    language = "nl",
    aliases = c("titel", "naam", "titel"),
    target = "json"
  )

  payload <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expect_identical(payload$aliases$set, "titel|naam")
})

test_that("a single alias is accepted", {
  result <- wb_translate_entity(
    entity_id = "P32",
    language = "nl",
    aliases = "naam",
    target = "json"
  )

  payload <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expect_identical(payload$aliases$set, "naam")
})


# Combined translation ----------------------------------------------------

test_that("all linguistic metadata can be translated together", {
  result <- wb_translate_entity(
    entity_id = "P32",
    language = "nl",
    label = "titel",
    description = "gepubliceerde naam van een werk",
    aliases = c("naam", "werktitel"),
    target = "json"
  )

  payload <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expect_named(payload, c("label", "description", "aliases"))

  expect_identical(payload$label$value, "titel")
  expect_identical(
    payload$description$value,
    "gepubliceerde naam van een werk"
  )
  expect_identical(payload$aliases$set, "naam|werktitel")

  for (operation in payload) {
    expect_identical(operation$id, "P32")
    expect_identical(operation$language, "nl")
  }
})


# Optional metadata -------------------------------------------------------

test_that("omitted metadata does not generate update operations", {
  result <- wb_translate_entity(
    entity_id = "P32",
    language = "nl",
    label = "titel",
    description = NULL,
    aliases = NULL,
    target = "json"
  )

  payload <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expect_named(payload, "label")
  expect_null(payload$description)
  expect_null(payload$aliases)
})

test_that("a label is not required for metadata translation", {
  result <- wb_translate_entity(
    entity_id = "P32",
    language = "nl",
    label = NULL,
    description = "gepubliceerde naam van een werk",
    aliases = "werktitel",
    target = "json"
  )

  payload <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expect_named(payload, c("description", "aliases"))
  expect_null(payload$label)
})


# Identifier normalisation ------------------------------------------------

test_that("item and property identifiers are normalised", {
  identifiers <- c("p32", "q42", "P32", "Q42")

  for (id in identifiers) {
    result <- wb_translate_entity(
      entity_id = id,
      language = "nl",
      label = "titel",
      target = "json"
    )

    payload <- jsonlite::fromJSON(result, simplifyVector = FALSE)

    expect_identical(payload$label$id, toupper(id))
  }
})


# Unicode preservation ----------------------------------------------------

test_that("Unicode metadata is preserved", {
  result <- wb_translate_entity(
    entity_id = "P32",
    language = "hu",
    label = "mű címe",
    description = "egy mű közzétett megnevezése",
    aliases = c("cím", "elnevezés"),
    target = "json"
  )

  payload <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expect_identical(payload$label$value, "mű címe")
  expect_identical(
    payload$description$value,
    "egy mű közzétett megnevezése"
  )
  expect_identical(payload$aliases$set, "cím|elnevezés")
})


# Semantic statement protection -------------------------------------------

test_that("translation only generates linguistic metadata operations", {
  result <- wb_translate_entity(
    entity_id = "P32",
    language = "nl",
    label = "titel",
    description = "naam van een werk",
    aliases = "werktitel",
    target = "json"
  )

  payload <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  actions <- vapply(
    payload,
    function(x) x$action,
    character(1)
  )

  expect_identical(
    unname(actions),
    c("wbsetlabel", "wbsetdescription", "wbsetaliases")
  )

  for (operation in payload) {
    expect_false(any(
      names(operation) %in% c(
        "claims", "statements", "qualifiers",
        "references", "datatype", "data"
      )
    ))
  }
})


# Default output ----------------------------------------------------------

test_that("JSON is the default output target", {
  result <- wb_translate_entity(
    entity_id = "P32",
    language = "nl",
    label = "titel"
  )

  expect_true(jsonlite::validate(result))
})


# JSON file output --------------------------------------------------------

test_that("translation JSON can be written to a file", {
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)

  result <- wb_translate_entity(
    entity_id = "P32",
    language = "nl",
    label = "titel",
    description = "gepubliceerde naam van een werk",
    target = "json",
    path = path
  )

  expect_true(file.exists(path))

  expect_identical(
    jsonlite::fromJSON(path, simplifyVector = FALSE),
    jsonlite::fromJSON(result, simplifyVector = FALSE)
  )
})
