# Duplicate property label -------------------------------------

test_that("duplicate property labels are resolved", {
  error <- list(
    code = "failed-save",
    info = "The save has failed.",
    messages = list(
      list(
        name = "wikibase-api-failed-save",
        parameters = list()
      ),
      list(
        name = "wikibase-validator-label-conflict",
        parameters = list(
          "title", "en", "[[Property:P9|P9]]"
        )
      )
    )
  )

  result <- resolve_api_error(error)

  expect_type(result, "character")

  expect_true(
    "API error code: failed-save" %in% result
  )

  expect_true(
    paste(
      'Label "title" already exists in language',
      '"en" on property P9.'
    ) %in% result
  )
})

# Unknown validation messages ----------------------------------

test_that("unknown validation messages are preserved", {
  error <- list(
    code = "failed-save",
    info = "The save has failed.",
    messages = list(
      list(
        name = "unknown-validator",
        parameters = list("parameter1", "parameter2")
      )
    )
  )

  result <- resolve_api_error(error)

  expect_true(
    "unknown-validator: parameter1: parameter2" %in% result
  )
})

# Missing nested messages --------------------------------------

test_that("API errors without nested messages are resolved", {
  error <- list(
    code = "badtoken",
    info = "Invalid CSRF token."
  )

  expect_identical(
    resolve_api_error(error),
    c(
      "x" = "API error code: badtoken",
      "i" = "Invalid CSRF token."
    )
  )
})

# Missing error details ----------------------------------------

test_that("missing API error details are handled", {
  expect_identical(
    resolve_api_error(list()),
    c(
      "x" = "API error code: unknown",
      "i" = "No explanatory message returned by the API."
    )
  )
})
