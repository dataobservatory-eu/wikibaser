# Session validation -----------------------------------------------

test_that("wb_create_entity rejects invalid live sessions", {
  expect_error(
    wb_create_entity(
      session = NULL,
      labels = c(en = "title"),
      target = "wikibase"
    )
  )
  
  expect_error(
    wb_create_entity(
      session = list(),
      labels = c(en = "title"),
      target = "wikibase"
    )
  )
})

test_that("wb_create_entity permits JSON output without a session", {
  result <- wb_create_entity(
    labels = c(en = "title")
  )
  
  expect_s3_class(result, "json")
  expect_true(jsonlite::validate(result))
})

test_that("wb_create_entity rejects invalid entity types", {
  expect_error(
    wb_create_entity(
      session = NULL,
      type = "invalid",
      labels = c(en = "title")
    )
  )
})

test_that("wb_create_entity requires a datatype for properties", {
  session <- structure(list(), class = "wikibase_session")

  expect_error(
    wb_create_entity(
      session = session,
      type = "property",
      labels = c(en = "title")
    )
  )
})

test_that("wb_create_entity rejects invalid property datatypes", {
  session <- structure(list(), class = "wikibase_session")

  invalid_datatypes <- list(
    "",
    NA_character_,
    character(0),
    1,
    c("string", "url")
  )

  for (datatype in invalid_datatypes) {
    expect_error(
      wb_create_entity(
        session = session,
        type = "property",
        labels = c(en = "title"),
        datatype = datatype
      )
    )
  }
})

test_that("wb_create_entity rejects datatypes for items", {
  session <- structure(list(), class = "wikibase_session")

  expect_error(
    wb_create_entity(
      session = session,
      type = "item",
      labels = c(en = "title"),
      datatype = "string"
    )
  )
})

test_that("wb_create_entity rejects invalid labels", {
  session <- structure(list(), class = "wikibase_session")

  expect_error(
    wb_create_entity(
      session = session,
      type = "property",
      datatype = "string",
      labels = "title"
    )
  )

  expect_error(
    wb_create_entity(
      session = session,
      type = "item",
      labels = NULL
    )
  )
})

test_that("wb_create_entity rejects invalid descriptions", {
  session <- structure(list(), class = "wikibase_session")

  expect_error(
    wb_create_entity(
      session = session,
      type = "property",
      datatype = "string",
      labels = c(en = "title"),
      descriptions = "invalid description"
    )
  )
})
