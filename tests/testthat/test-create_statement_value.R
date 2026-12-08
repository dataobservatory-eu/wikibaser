# Supported datatypes -----------------------------------------------------

test_that("simple statement values are encoded correctly", {
  values <- c(
    string = "Example",
    `external-id` = "P1628",
    url = "http://www.w3.org/2002/07/owl#equivalentProperty",
    commonsMedia = "Example.jpg"
  )
  
  for (datatype in names(values)) {
    value <- unname(values[datatype])
    result <- create_statement_value(value, datatype)
    
    expect_identical(jsonlite::fromJSON(result), value)
  }
})


# JSON encoding -----------------------------------------------------------

test_that("special characters are preserved", {
  values <- c(
    'A "quoted" value',
    "A backslash \\",
    "A newline\n",
    "Ekvivalens tulajdonság"
  )
  
  for (value in values) {
    result <- create_statement_value(value, "string")
    expect_identical(jsonlite::fromJSON(result), value)
  }
})


# Unsupported datatypes ---------------------------------------------------

test_that("structured datatypes are rejected", {
  datatypes <- c(
    "wikibase-item",
    "wikibase-property",
    "monolingualtext",
    "time",
    "quantity",
    "globe-coordinate"
  )
  
  for (datatype in datatypes) {
    expect_error(
      create_statement_value("Example", datatype),
      class = "wikibaser_unsupported_datatype"
    )
  }
})

test_that("invalid datatypes are rejected", {
  expect_error(create_statement_value("Example", "unknown"))
  expect_error(create_statement_value("Example", NA_character_))
  expect_error(create_statement_value("Example", NULL))
  expect_error(create_statement_value("Example", c("string", "url")))
  expect_error(create_statement_value("Example", 1))
})


# Invalid values ----------------------------------------------------------

test_that("invalid statement values are rejected", {
  expect_error(create_statement_value(NULL, "string"))
  expect_error(create_statement_value(NA_character_, "string"))
  expect_error(create_statement_value(character(), "string"))
  expect_error(create_statement_value("", "string"))
  expect_error(create_statement_value(" ", "string"))
  expect_error(create_statement_value(123, "string"))
  expect_error(create_statement_value(c("a", "b"), "string"))
})