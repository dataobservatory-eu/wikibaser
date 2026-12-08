# Session validation -----------------------------------------------

test_that("wb_create_entity rejects invalid live sessions", {
  expect_error(
    wb_create_entity(
      session = NULL,
      labels = c(en = "title"),
      target = "wikibase"
    ),
    "An authenticated Wikibase session is required.",
    fixed = TRUE
  )

  expect_error(
    wb_create_entity(
      session = list(),
      labels = c(en = "title"),
      target = "wikibase"
    ),
    "An authenticated Wikibase session is required.",
    fixed = TRUE
  )
})

test_that("wb_create_entity permits JSON output without a session", {
  result <- wb_create_entity(
    labels = c(en = "title")
  )

  expect_s3_class(result, "json")
  expect_true(jsonlite::validate(result))
})


# Entity type and destination validation ----------------------------

test_that("wb_create_entity rejects invalid entity types", {
  expect_error(
    wb_create_entity(
      type = "invalid",
      labels = c(en = "title")
    )
  )
})

test_that("wb_create_entity rejects invalid destinations", {
  expect_error(
    wb_create_entity(
      labels = c(en = "title"),
      target = "invalid"
    )
  )
})


# Datatype validation -----------------------------------------------

test_that("wb_create_entity requires a datatype for properties", {
  expect_error(
    wb_create_entity(
      type = "property",
      labels = c(en = "title")
    ),
    "A property datatype is required.",
    fixed = TRUE
  )
})

test_that("wb_create_entity rejects invalid property datatypes", {
  invalid_datatypes <- list(
    "",
    " ",
    NA_character_,
    character(0),
    1,
    c("string", "url")
  )

  for (datatype in invalid_datatypes) {
    expect_error(
      wb_create_entity(
        type = "property",
        labels = c(en = "title"),
        datatype = datatype
      ),
      "A property datatype is required.",
      fixed = TRUE
    )
  }
})

test_that("wb_create_entity rejects datatypes for items", {
  expect_error(
    wb_create_entity(
      type = "item",
      labels = c(en = "title"),
      datatype = "string"
    ),
    "Items cannot have a datatype.",
    fixed = TRUE
  )
})


# Descriptive metadata validation -----------------------------------

test_that("wb_create_entity rejects invalid labels", {
  invalid_labels <- list(
    NULL,
    "title",
    character(0),
    c(en = ""),
    c(en = NA_character_),
    c(en = "title", en = "name")
  )

  for (labels in invalid_labels) {
    expect_error(
      wb_create_entity(labels = labels),
      "Expected a non-empty character vector named by language.",
      fixed = TRUE
    )
  }
})

test_that("wb_create_entity rejects invalid descriptions", {
  invalid_descriptions <- list(
    "invalid description",
    character(0),
    c(en = ""),
    c(en = NA_character_),
    c(en = "description", en = "definition")
  )

  for (descriptions in invalid_descriptions) {
    expect_error(
      wb_create_entity(
        labels = c(en = "title"),
        descriptions = descriptions
      ),
      "Expected a non-empty character vector named by language.",
      fixed = TRUE
    )
  }
})


# Alias validation --------------------------------------------------

test_that("wb_create_entity rejects invalid aliases", {
  invalid_aliases <- list(
    "alternative title",
    c(en = "alternative title"),
    list("alternative title"),
    list(en = character(0)),
    list(en = NA_character_),
    list(en = ""),
    list(en = " "),
    list(en = 1),
    list(en = "title", en = "name")
  )

  for (aliases in invalid_aliases) {
    expect_error(
      wb_create_entity(
        labels = c(en = "title"),
        aliases = aliases
      )
    )
  }
})


# Minimal item creation payload -------------------------------------

test_that("wb_create_entity prepares a minimal item payload", {
  result <- wb_create_entity(
    type = "item",
    labels = c(en = "example item")
  )

  expect_s3_class(result, "json")
  expect_type(result, "character")
  expect_length(result, 1L)
  expect_true(jsonlite::validate(result))

  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expected <- list(
    labels = list(
      en = list(language = "en", value = "example item")
    )
  )

  expect_identical(parsed, expected)
})


# Property creation payload -----------------------------------------

test_that("wb_create_entity prepares a property creation payload", {
  result <- wb_create_entity(
    type = "property",
    datatype = "wikibase-item",
    labels = c(
      en = "instance of",
      nl = "instantie van"
    ),
    descriptions = c(
      en = "class of which the subject is an instance",
      nl = "klasse waarvan het onderwerp een instantie is"
    ),
    target = "json"
  )

  expect_s3_class(result, "json")
  expect_true(jsonlite::validate(result))

  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expected <- list(
    labels = list(
      en = list(language = "en", value = "instance of"),
      nl = list(language = "nl", value = "instantie van")
    ),
    descriptions = list(
      en = list(
        language = "en",
        value = "class of which the subject is an instance"
      ),
      nl = list(
        language = "nl",
        value = "klasse waarvan het onderwerp een instantie is"
      )
    ),
    datatype = "wikibase-item"
  )

  expect_identical(parsed, expected)
})


# Multilingual metadata ---------------------------------------------

test_that("wb_create_entity preserves multilingual characters", {
  result <- wb_create_entity(
    type = "property",
    datatype = "url",
    labels = c(
      en = "equivalent property",
      nl = "equivalente eigenschap",
      hu = "ekvivalens tulajdonság"
    )
  )

  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expect_named(parsed$labels, c("en", "nl", "hu"))

  expect_identical(
    parsed$labels$hu$value,
    "ekvivalens tulajdonság"
  )

  expect_identical(
    parsed$labels$nl$value,
    "equivalente eigenschap"
  )
})

test_that("wb_create_entity preserves language order", {
  result <- wb_create_entity(
    labels = c(nl = "titel", en = "title", hu = "cím")
  )

  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expect_named(parsed$labels, c("nl", "en", "hu"))
})


# Alias payload -----------------------------------------------------

test_that("wb_create_entity preserves multilingual alias arrays", {
  result <- wb_create_entity(
    type = "property",
    datatype = "wikibase-item",
    labels = c(
      en = "instance of",
      nl = "instantie van"
    ),
    aliases = list(
      en = c("is a", "has type"),
      nl = "is een"
    )
  )

  expect_true(jsonlite::validate(result))

  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expected <- list(
    en = list(
      list(language = "en", value = "is a"),
      list(language = "en", value = "has type")
    ),
    nl = list(
      list(language = "nl", value = "is een")
    )
  )

  expect_identical(parsed$aliases, expected)
  expect_length(parsed$aliases$en, 2L)
  expect_length(parsed$aliases$nl, 1L)
  expect_null(names(parsed$aliases$en))
  expect_null(names(parsed$aliases$nl))
})


# Optional metadata -------------------------------------------------

test_that("wb_create_entity omits unspecified metadata", {
  result <- wb_create_entity(
    type = "property",
    datatype = "string",
    labels = c(en = "example property")
  )

  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expect_named(parsed, c("labels", "datatype"))
  expect_null(parsed$descriptions)
  expect_null(parsed$aliases)
  expect_null(parsed$claims)
})

test_that("wb_create_entity omits datatype for items", {
  result <- wb_create_entity(
    type = "item",
    labels = c(en = "example item")
  )

  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expect_null(parsed$datatype)
})


# Payload independence ----------------------------------------------

test_that("wb_create_entity excludes API request metadata", {
  result <- wb_create_entity(
    type = "property",
    datatype = "string",
    labels = c(en = "example property")
  )

  parsed <- jsonlite::fromJSON(result, simplifyVector = FALSE)

  expect_null(parsed$id)
  expect_null(parsed$type)
  expect_null(parsed$action)
  expect_null(parsed$new)
  expect_null(parsed$token)
  expect_null(parsed$session)
  expect_null(parsed$url)
})


# JSON file output --------------------------------------------------

test_that("wb_create_entity rejects invalid output paths", {
  invalid_paths <- list(
    "",
    " ",
    NA_character_,
    character(0),
    1,
    c("first.json", "second.json")
  )

  for (path in invalid_paths) {
    expect_error(
      wb_create_entity(
        labels = c(en = "title"),
        path = path
      ),
      "An output filename is required.",
      fixed = TRUE
    )
  }
})

test_that("wb_create_entity rejects paths for live creation", {
  session <- structure(list(), class = "wikibase_session")

  expect_error(
    wb_create_entity(
      session = session,
      labels = c(en = "title"),
      target = "wikibase",
      path = tempfile(fileext = ".json")
    ),
    "An output filename is only supported for JSON.",
    fixed = TRUE
  )
})

test_that("wb_create_entity writes the requested JSON file", {
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)

  result <- wb_create_entity(
    type = "property",
    datatype = "string",
    labels = c(
      en = "title",
      nl = "titel",
      hu = "cím"
    ),
    target = "json",
    path = path
  )

  expect_true(file.exists(path))
  expect_s3_class(result, "json")

  written <- paste(
    readLines(path, encoding = "UTF-8"),
    collapse = "\n"
  )

  expect_true(jsonlite::validate(written))
  expect_identical(written, as.character(result))

  parsed <- jsonlite::fromJSON(written, simplifyVector = FALSE)

  expect_identical(parsed$labels$hu$value, "cím")
  expect_identical(parsed$datatype, "string")
})


# Alias terms -------------------------------------------------------

test_that("create_entity_terms converts a single alias", {
  result <- create_entity_terms(
    list(en = "is a"),
    argument = "aliases"
  )

  expect_identical(
    result,
    list(en = list(list(language = "en", value = "is a")))
  )
})

test_that("create_entity_terms converts multilingual aliases", {
  result <- create_entity_terms(
    list(en = c("is a", "has type"), nl = "is een"),
    argument = "aliases"
  )

  expect_identical(
    result,
    list(
      en = list(
        list(language = "en", value = "is a"),
        list(language = "en", value = "has type")
      ),
      nl = list(
        list(language = "nl", value = "is een")
      )
    )
  )
})

test_that("create_entity_terms preserves alias Unicode and order", {
  result <- create_entity_terms(
    list(hu = c("típus", "osztály"), en = "type"),
    argument = "aliases"
  )

  expect_identical(names(result), c("hu", "en"))
  expect_identical(result$hu[[1]]$value, "típus")
  expect_identical(result$hu[[2]]$value, "osztály")
})

test_that("create_entity_terms produces unnamed alias arrays", {
  result <- create_entity_terms(
    list(en = c(first = "is a", second = "has type")),
    argument = "aliases"
  )

  expect_null(names(result$en))
  expect_length(result$en, 2L)
})

test_that("create_entity_terms rejects invalid alias lists", {
  invalid <- list(
    NULL, list(), "alias", c(en = "alias"),
    list("alias"), setNames(list("alias"), ""),
    setNames(list("alias"), " "),
    setNames(list("alias"), NA_character_),
    list(en = "alias", en = "alternative")
  )

  for (x in invalid) {
    expect_error(
      create_entity_terms(x, "aliases"),
      "Expected a non-empty list named by language.",
      fixed = TRUE
    )
  }
})

test_that("create_entity_terms rejects invalid alias values", {
  invalid <- list(
    list(en = character(0)), list(en = NA_character_),
    list(en = ""), list(en = " "), list(en = 1),
    list(en = NULL), list(en = c("alias", NA_character_))
  )

  for (x in invalid) {
    expect_error(
      create_entity_terms(x, "aliases"),
      "Expected non-empty character vectors of aliases.",
      fixed = TRUE
    )
  }
})
