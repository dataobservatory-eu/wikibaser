# Real identifiers
test_that("real identifiers are accepted for both targets", {
  for (target in c("json", "wikibase")) {
    expect_identical(validate_identifier_syntax("Q42", target), "Q42")
    expect_identical(validate_identifier_syntax("P31", target), "P31")
  }
})

# Simulated identifiers
test_that("simulated identifiers are accepted only for JSON", {
  expect_identical(validate_identifier_syntax("R1", "json"), "R1")
  expect_identical(validate_identifier_syntax("S1", "json"), "S1")

  expect_error(validate_identifier_syntax("R1", "wikibase"))
  expect_error(validate_identifier_syntax("S1", "wikibase"))
})

# Case normalisation
test_that("lowercase identifiers are normalised", {
  expect_identical(validate_identifier_syntax("q42"), "Q42")
  expect_identical(validate_identifier_syntax("p31"), "P31")
  expect_identical(validate_identifier_syntax("r1"), "R1")
  expect_identical(validate_identifier_syntax("s1"), "S1")
})

# Invalid identifier syntax
test_that("malformed identifiers are rejected", {
  invalid <- c(
    "", "P", "Q", "R", "S",
    "P0", "Q0", "R0", "S0",
    "P01", "Q01", "R01", "S01",
    "P-1", "Q1.5", "X42", "42",
    " P31", "P31 ", "P 31", "P31a"
  )

  for (id in invalid) {
    expect_error(validate_identifier_syntax(id))
  }
})

# Invalid argument types and lengths
test_that("invalid identifier arguments are rejected", {
  expect_error(validate_identifier_syntax(NULL))
  expect_error(validate_identifier_syntax(NA_character_))
  expect_error(validate_identifier_syntax(42))
  expect_error(validate_identifier_syntax(TRUE))
  expect_error(validate_identifier_syntax(character()))
  expect_error(validate_identifier_syntax(c("P31", "P32")))
})

# Invalid output destination
test_that("unsupported targets are rejected", {
  expect_error(validate_identifier_syntax("P31", "csv"))
})
