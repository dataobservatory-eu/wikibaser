# Parameter validation -----------------------------------------------------

test_that("wb_list_entities rejects invalid entity types", {
  invalid_types <- list(
    NULL, character(), NA_character_, 42,
    "", "invalid", "form", "sense", c("item", "invalid")
  )

  for (type in invalid_types) {
    expect_error(
      wb_list_entities(type = type),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("wb_list_entities rejects invalid lower bounds", {
  invalid_bounds <- list(
    NA_real_, Inf, -Inf, NaN, 0, -1,
    1.5, "10", c(1, 2), numeric()
  )

  for (value in invalid_bounds) {
    expect_error(
      wb_list_entities(from = value),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("wb_list_entities rejects invalid upper bounds", {
  invalid_bounds <- list(
    NA_real_, Inf, -Inf, NaN, 0, -1,
    1.5, "10", c(1, 2), numeric()
  )

  for (value in invalid_bounds) {
    expect_error(
      wb_list_entities(to = value),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("wb_list_entities rejects reversed numeric bounds", {
  expect_error(
    wb_list_entities(from = 100, to = 10),
    class = "wikibaser_argument_error"
  )
})


test_that("wb_list_entities rejects an invalid session", {
  expect_error(
    wb_list_entities(session = list()),
    class = "wikibaser_invalid_session"
  )
})

# Mock API response fixtures -----------------------------------------------

entity_list_response <- function(body) {
  httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "application/json"),
    body = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE))
  )
}

entity_list_siteinfo <- function(lexeme = TRUE, main = TRUE) {
  namespaces <- list(
    "0" = list(id = 0L, name = ""),
    "120" = list(
      id = 120L, name = "Property", canonical = "Property"
    )
  )

  if (!main) {
    namespaces[["122"]] <- list(
      id = 122L, name = "Item", canonical = "Item"
    )
  }

  if (lexeme) {
    namespaces[["146"]] <- list(
      id = 146L, name = "Lexeme", canonical = "Lexeme"
    )
  }

  entity_list_response(list(
    query = list(namespaces = namespaces)
  ))
}

entity_list_pages <- function(ids = character(), page_ids = integer(),
                              continuation = NULL) {
  pages <- Map(function(id, page_id) {
    list(pageid = page_id, title = id)
  }, ids, page_ids)

  body <- list(query = list(allpages = unname(pages)))

  if (!is.null(continuation)) {
    body$continue <- list(
      continue = "-||", apcontinue = continuation
    )
  }

  entity_list_response(body)
}

# Namespace discovery ------------------------------------------------------

test_that("wb_list_entities discovers a dedicated item namespace", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(main = FALSE),
    entity_list_pages(c("Item:Q1", "Item:Q3"), c(1L, 3L))
  ))

  entities <- wb_list_entities(type = "item")

  expect_identical(entities$id, c("Q1", "Q3"))
  expect_identical(entities$entity_type, rep("item", 2))
})


test_that("wb_list_entities recognises localised namespace names", {
  siteinfo <- entity_list_response(list(
    query = list(namespaces = list(
      "0" = list(id = 0L, name = ""),
      "120" = list(
        id = 120L, name = "Tulajdonság", canonical = "Property"
      )
    ))
  ))

  httr2::local_mocked_responses(list(
    siteinfo,
    entity_list_pages("Tulajdonság:P1", 1L)
  ))

  entities <- wb_list_entities(type = "property")

  expect_identical(entities$id, "P1")
  expect_identical(entities$entity_type, "property")
})

# Entity type selection ----------------------------------------------------

test_that("wb_list_entities enumerates all supported entity types", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages(c("Q1", "Q2"), c(1L, 2L)),
    entity_list_pages("Property:P1", 3L),
    entity_list_pages("Lexeme:L1", 4L)
  ))

  entities <- wb_list_entities()

  expect_s3_class(entities, "tbl_df")
  expect_named(entities, c("id", "entity_type", "page_id"))
  expect_identical(entities$id, c("Q1", "Q2", "P1", "L1"))
  expect_identical(
    entities$entity_type, c("item", "item", "property", "lexeme")
  )
  expect_identical(entities$page_id, 1:4)
})


test_that("wb_list_entities enumerates properties independently", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages(c("Property:P1", "Property:P7"), c(1L, 7L))
  ))

  entities <- wb_list_entities(type = "property")

  expect_identical(entities$id, c("P1", "P7"))
  expect_identical(entities$entity_type, rep("property", 2))
})


test_that("wb_list_entities enumerates lexemes independently", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages(c("Lexeme:L1", "Lexeme:L5"), c(1L, 5L))
  ))

  entities <- wb_list_entities(type = "lexeme")

  expect_identical(entities$id, c("L1", "L5"))
  expect_identical(entities$entity_type, rep("lexeme", 2))
})


test_that("wb_list_entities accepts multiple entity types", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages("Q1", 1L),
    entity_list_pages("Property:P1", 2L)
  ))

  entities <- wb_list_entities(type = c("item", "property"))

  expect_identical(entities$id, c("Q1", "P1"))
  expect_identical(entities$entity_type, c("item", "property"))
})


test_that("wb_list_entities does not repeat duplicate entity types", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages("Q1", 1L)
  ))

  entities <- wb_list_entities(type = c("item", "item"))

  expect_identical(entities$id, "Q1")
})


# Unsupported entity types -------------------------------------------------

test_that("wb_list_entities skips unavailable default entity types", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(lexeme = FALSE),
    entity_list_pages("Q1", 1L),
    entity_list_pages("Property:P1", 2L)
  ))

  entities <- wb_list_entities()

  expect_identical(entities$id, c("Q1", "P1"))
})


test_that("wb_list_entities rejects explicitly unavailable entity types", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(lexeme = FALSE)
  ))

  expect_error(
    wb_list_entities(type = "lexeme"),
    "Entity namespaces unavailable"
  )
})

# Pagination and ordering --------------------------------------------------

test_that("wb_list_entities orders identifiers numerically", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages(
      c("Q1", "Q10", "Q100", "Q2"), c(1L, 10L, 100L, 2L)
    )
  ))

  entities <- wb_list_entities(type = "item")

  expect_identical(entities$id, c("Q1", "Q2", "Q10", "Q100"))
  expect_identical(entities$page_id, c(1L, 2L, 10L, 100L))
})


test_that("wb_list_entities follows API continuation", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages(
      c("Q1", "Q10"), c(1L, 10L),
      continuation = "Q2"
    ),
    entity_list_pages(
      c("Q2", "Q20"), c(2L, 20L),
      continuation = "Q3"
    ),
    entity_list_pages("Q3", 3L)
  ))

  entities <- wb_list_entities(type = "item")

  expect_identical(
    entities$id, c("Q1", "Q2", "Q3", "Q10", "Q20")
  )
  expect_identical(entities$page_id, c(1L, 2L, 3L, 10L, 20L))
  expect_false(anyDuplicated(entities$id) > 0L)
})

# Numeric range filtering --------------------------------------------------

test_that("wb_list_entities applies inclusive numeric bounds", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages(
      c("Q1", "Q10", "Q100", "Q11", "Q2", "Q20"),
      c(1L, 10L, 100L, 11L, 2L, 20L)
    )
  ))

  entities <- wb_list_entities(type = "item", from = 10, to = 20)

  expect_identical(entities$id, c("Q10", "Q11", "Q20"))
  expect_identical(entities$page_id, c(10L, 11L, 20L))
})


test_that("wb_list_entities accepts a lower bound alone", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages(c("Q1", "Q10", "Q2"), c(1L, 10L, 2L))
  ))

  entities <- wb_list_entities(type = "item", from = 2)

  expect_identical(entities$id, c("Q2", "Q10"))
})


test_that("wb_list_entities accepts an upper bound alone", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages(c("Q1", "Q10", "Q2"), c(1L, 10L, 2L))
  ))

  entities <- wb_list_entities(type = "item", to = 2)

  expect_identical(entities$id, c("Q1", "Q2"))
})


test_that("wb_list_entities applies bounds to each entity type", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages(c("Q1", "Q2", "Q3"), c(1L, 2L, 3L)),
    entity_list_pages(c("Property:P1", "Property:P2"), c(4L, 5L)),
    entity_list_pages(c("Lexeme:L2", "Lexeme:L3"), c(6L, 7L))
  ))

  entities <- wb_list_entities(from = 2, to = 2)

  expect_identical(entities$id, c("Q2", "P2", "L2"))
})

# Empty results ------------------------------------------------------------

test_that("wb_list_entities returns a typed empty tibble", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages()
  ))

  entities <- wb_list_entities(type = "item")

  expect_s3_class(entities, "tbl_df")
  expect_equal(nrow(entities), 0L)
  expect_named(entities, c("id", "entity_type", "page_id"))
  expect_type(entities$id, "character")
  expect_type(entities$entity_type, "character")
  expect_type(entities$page_id, "integer")
})


test_that("wb_list_entities returns no rows outside existing ranges", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages(c("Q1", "Q3"), c(1L, 3L))
  ))

  entities <- wb_list_entities(type = "item", from = 10, to = 20)

  expect_equal(nrow(entities), 0L)
  expect_type(entities$id, "character")
  expect_type(entities$page_id, "integer")
})

# Entity identifier filtering ----------------------------------------------

test_that("wb_list_entities excludes invalid entity titles", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages(
      c("Q1", "Q0", "Q01", "Q2/test", "Main Page", "Q3"),
      seq_len(6)
    )
  ))

  entities <- wb_list_entities(type = "item")

  expect_identical(entities$id, c("Q1", "Q3"))
  expect_identical(entities$page_id, c(1L, 6L))
})


test_that("wb_list_entities excludes subordinate lexeme entities", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_pages(
      c("Lexeme:L1", "Lexeme:L1-F1", "Lexeme:L1-S1"),
      c(1L, 2L, 3L)
    )
  ))

  entities <- wb_list_entities(type = "lexeme")

  expect_identical(entities$id, "L1")
  expect_identical(entities$page_id, 1L)
})

# API error handling -------------------------------------------------------

test_that("wb_list_entities reports namespace discovery API errors", {
  httr2::local_mocked_responses(list(
    entity_list_response(list(
      error = list(
        code = "permissiondenied",
        info = "Permission denied."
      )
    ))
  ))

  expect_error(
    wb_list_entities(),
    class = "wikibaser_api_error"
  )
})


test_that("wb_list_entities reports enumeration API errors", {
  httr2::local_mocked_responses(list(
    entity_list_siteinfo(),
    entity_list_response(list(
      error = list(
        code = "badvalue",
        info = "Invalid namespace."
      )
    ))
  ))

  expect_error(
    wb_list_entities(type = "item"),
    class = "wikibaser_api_error"
  )
})
