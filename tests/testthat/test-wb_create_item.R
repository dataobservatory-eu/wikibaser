test_that("wb_create_item forwards arguments to wb_create_entity", {
  local_mocked_bindings(
    wb_create_entity = function(...) list(...)
  )

  labels <- c(en = "Shocking Blue", nl = "Shocking Blue")
  descriptions <- c(en = "Dutch rock band")
  aliases <- list(en = "Shocking Blue band")

  result <- wb_create_item(
    session = "mock_session",
    labels = labels,
    descriptions = descriptions,
    aliases = aliases,
    target = "wikibase",
    path = NULL
  )

  expect_identical(
    result,
    list(
      session = "mock_session",
      type = "item",
      labels = labels,
      descriptions = descriptions,
      aliases = aliases,
      target = "wikibase",
      path = NULL
    )
  )
})

test_that("wb_create_item defaults to JSON output", {
  local_mocked_bindings(
    wb_create_entity = function(...) list(...)
  )

  result <- wb_create_item(
    labels = c(en = "Shocking Blue"),
    path = "item.json"
  )

  expect_identical(result$target, "json")
  expect_identical(result$type, "item")
  expect_identical(result$path, "item.json")
  expect_null(result$session)
  expect_null(result$descriptions)
  expect_null(result$aliases)
})
