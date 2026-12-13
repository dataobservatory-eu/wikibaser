# Fixtures ---------------------------------------------------------------

federation_item_fixture <- function(
  id,
  label = "Shocking Blue",
  description = "Dutch rock band",
  claims = list()
) {
  list(
    id = id,
    type = "item",
    labels = list(
      en = list(language = "en", value = label)
    ),
    descriptions = list(
      en = list(language = "en", value = description)
    ),
    claims = claims
  )
}

item_source_namespace <- "https://source.example/entity/"
item_target_namespace <- "https://target.example/entity/"

federation_item_mock_get_entity <- function(id, ...) {
  switch(id,
    Q1 = federation_item_fixture("Q1"),
    Q2 = federation_item_fixture("Q2"),
    Q3 = federation_item_fixture(
      "Q3",
      label = "Shocking Blue band"
    ),
    Q4 = federation_item_fixture(
      "Q4",
      description = "Rock group from the Netherlands"
    ),
    P8 = list(
      id = "P8",
      type = "property",
      datatype = "url"
    ),
    P9 = list(
      id = "P9",
      type = "property",
      datatype = "string"
    ),
    stop("Unexpected fixture identifier: ", id)
  )
}

federation_item_preview <- function(...) {
  jsonlite::fromJSON(
    wb_federate_item(
      source_id = "Q1",
      source_namespace = item_source_namespace,
      target_namespace = item_target_namespace,
      target = "json",
      ...
    ),
    simplifyVector = FALSE
  )
}


# Identifier validation --------------------------------------------------

test_that("invalid source item identifiers are rejected", {
  expect_error(wb_federate_item(source_id = "P31"))
  expect_error(wb_federate_item(source_id = "R1"))
  expect_error(wb_federate_item(source_id = "Q0"))
})

test_that("invalid target item identifiers are rejected", {
  expect_error(federation_item_preview(target_id = "P31"))
  expect_error(federation_item_preview(target_id = "S1"))
  expect_error(federation_item_preview(target_id = "R0"))
})

test_that("simulated items are rejected for live federation", {
  expect_error(
    wb_federate_item(
      source_id = "Q1",
      target_id = "R1",
      target = "wikibase"
    )
  )
})

test_that("equivalence properties require property identifiers", {
  expect_error(
    federation_item_preview(equivalence_source_pid = "Q2"),
    "Expected a property identifier"
  )

  expect_error(
    federation_item_preview(equivalence_target_pid = "Q2"),
    "Expected a property identifier"
  )
})


# Simulated item creation ------------------------------------------------

test_that("new simulated items receive a default RID", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  result <- federation_item_preview()

  expect_identical(result$source_id, "Q1")
  expect_identical(result$target_id, "R1")
  expect_identical(result$item_relationship, "owl:sameAs")
  expect_true(result$simulated)
})

test_that("explicit simulated identifiers are preserved", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  result <- federation_item_preview(target_id = "R42")

  expect_identical(result$target_id, "R42")
  expect_identical(
    result$target_uri,
    paste0(item_target_namespace, "R42")
  )
  expect_true(result$simulated)
})

test_that("lowercase simulated identifiers are normalised", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  result <- federation_item_preview(target_id = "r42")

  expect_identical(result$target_id, "R42")
})


# Descriptive metadata ---------------------------------------------------

test_that("simulated items preserve descriptive metadata", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  result <- federation_item_preview()

  expect_identical(
    result$creation$labels$en$value,
    "Shocking Blue"
  )

  expect_identical(
    result$creation$descriptions$en$value,
    "Dutch rock band"
  )

  expect_null(result$creation$datatype)
  expect_null(result$creation$claims)
})

test_that("missing required languages prevent item creation", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  expect_error(
    federation_item_preview(match_languages = c("en", "nl")),
    "Missing labels"
  )
})


# Simulated equivalence statements ---------------------------------------

test_that("simulated statements reference the correct RID", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  result <- federation_item_preview(
    target_id = "R42",
    equivalence_target_pid = "P8"
  )

  statement <- result$target_statement$statement

  expect_identical(result$target_statement$status, "simulated")
  expect_identical(statement$entity, "R42")
  expect_identical(statement$property, "P8")
  expect_identical(statement$snaktype, "value")

  expect_identical(
    jsonlite::fromJSON(statement$value),
    paste0(item_source_namespace, "Q1")
  )
})

test_that("reciprocal previews reference the simulated item", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  result <- federation_item_preview(
    target_id = "R42",
    equivalence_source_pid = "P8",
    equivalence_target_pid = "P8"
  )

  expect_identical(result$source_statement$status, "proposed")
  expect_identical(result$target_statement$status, "simulated")

  expect_identical(
    jsonlite::fromJSON(result$source_statement$statement$value),
    paste0(item_target_namespace, "R42")
  )
})


# Existing item federation -----------------------------------------------

test_that("existing items can be federated", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  result <- federation_item_preview(
    target_id = "Q2",
    equivalence_target_pid = "P8"
  )

  expect_identical(result$target_id, "Q2")
  expect_false(result$simulated)
  expect_false(result$match_metadata)
  expect_identical(result$target_statement$status, "proposed")
})

test_that("identical metadata satisfies strict matching", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  result <- federation_item_preview(
    target_id = "Q2",
    match_metadata = TRUE
  )

  expect_identical(result$target_id, "Q2")
  expect_true(result$match_metadata)
})


# Semantic profile validation --------------------------------------------

test_that("different item labels are permitted by default", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  result <- federation_item_preview(target_id = "Q3")

  expect_identical(result$target_id, "Q3")
  expect_false(result$match_metadata)
})

test_that("different item descriptions are permitted by default", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  result <- federation_item_preview(target_id = "Q4")

  expect_identical(result$target_id, "Q4")
  expect_false(result$match_metadata)
})

test_that("strict matching rejects different item labels", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  expect_error(
    federation_item_preview(
      target_id = "Q3",
      match_metadata = TRUE
    ),
    "Item labels must be identical"
  )
})

test_that("strict matching rejects different item descriptions", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  expect_error(
    federation_item_preview(
      target_id = "Q4",
      match_metadata = TRUE
    ),
    "Item descriptions must be identical"
  )
})

test_that("unsupported semantic relationships are rejected", {
  expect_error(
    federation_item_preview(
      item_relationship = "skos:closeMatch"
    ),
    "Only owl:sameAs"
  )
})

test_that("metadata matching requires a logical scalar", {
  expect_error(
    federation_item_preview(match_metadata = "TRUE"),
    "Expected TRUE or FALSE"
  )

  expect_error(
    federation_item_preview(match_metadata = NA),
    "Expected TRUE or FALSE"
  )

  expect_error(
    federation_item_preview(match_metadata = c(TRUE, FALSE)),
    "Expected TRUE or FALSE"
  )
})

test_that("equivalence properties must have URL datatype", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  expect_error(
    federation_item_preview(
      target_id = "Q2",
      equivalence_target_pid = "P9"
    ),
    "must have URL datatype"
  )

  expect_error(
    federation_item_preview(
      equivalence_source_pid = "P9"
    ),
    "must have URL datatype"
  )
})


# Existing equivalence statements ----------------------------------------

test_that("existing equivalence statements are not recreated", {
  existing_claim <- list(
    id = "Q2$fixture",
    rank = "normal",
    mainsnak = list(
      datavalue = list(
        value = paste0(item_source_namespace, "Q1")
      )
    )
  )

  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_item_mock_get_entity(id)

      if (identical(id, "Q2")) {
        entity$claims <- list(P8 = list(existing_claim))
      }

      entity
    }
  )

  result <- federation_item_preview(
    target_id = "Q2",
    equivalence_target_pid = "P8"
  )

  expect_identical(result$target_statement$status, "existing")
  expect_identical(
    result$target_statement$statement$id,
    "Q2$fixture"
  )
})

test_that("deprecated equivalence statements do not prevent creation", {
  deprecated_claim <- list(
    id = "Q2$fixture",
    rank = "deprecated",
    mainsnak = list(
      datavalue = list(
        value = paste0(item_source_namespace, "Q1")
      )
    )
  )

  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_item_mock_get_entity(id)

      if (identical(id, "Q2")) {
        entity$claims <- list(P8 = list(deprecated_claim))
      }

      entity
    }
  )

  result <- federation_item_preview(
    target_id = "Q2",
    equivalence_target_pid = "P8"
  )

  expect_identical(result$target_statement$status, "proposed")
})


# Batch composition ------------------------------------------------------

test_that("independent previews preserve distinct RIDs", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  target_ids <- paste0("R", seq_len(3))

  results <- lapply(target_ids, function(id) {
    federation_item_preview(
      target_id = id,
      equivalence_target_pid = "P8"
    )
  })

  expect_identical(
    vapply(results, function(x) x$target_id, character(1)),
    target_ids
  )

  expect_identical(
    vapply(
      results,
      function(x) x$target_statement$statement$entity,
      character(1)
    ),
    target_ids
  )
})


# JSON file output -------------------------------------------------------

test_that("item federation previews can be written to JSON files", {
  local_mocked_bindings(
    wb_get_entity = federation_item_mock_get_entity
  )

  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)

  result <- federation_item_preview(
    target_id = "R42",
    path = path
  )

  expect_true(file.exists(path))

  expect_identical(
    jsonlite::fromJSON(path, simplifyVector = FALSE),
    result
  )
})


# Optional descriptions --------------------------------------------------

test_that("new items can be created without descriptions", {
  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_item_mock_get_entity(id)
      entity$descriptions <- NULL
      entity
    }
  )

  result <- federation_item_preview()

  expect_identical(result$creation$labels$en$value, "Shocking Blue")
  expect_null(result$creation$descriptions)
})

test_that("new items preserve only available descriptions", {
  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_item_mock_get_entity(id)

      entity$labels$nl <- list(
        language = "nl",
        value = "Shocking Blue"
      )

      entity
    }
  )

  result <- federation_item_preview(
    match_languages = c("en", "nl")
  )

  expect_named(result$creation$labels, c("en", "nl"))
  expect_named(result$creation$descriptions, "en")
  expect_null(result$creation$descriptions$nl)
})

test_that("strict matching permits both descriptions to be missing", {
  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_item_mock_get_entity(id)
      entity$descriptions <- NULL
      entity
    }
  )

  result <- federation_item_preview(
    target_id = "Q2",
    match_metadata = TRUE
  )

  expect_identical(result$target_id, "Q2")
  expect_true(result$match_metadata)
})

test_that("one-sided missing descriptions prevent strict matching", {
  for (missing_id in c("Q1", "Q2")) {
    local_mocked_bindings(
      wb_get_entity = function(id, ...) {
        entity <- federation_item_mock_get_entity(id)

        if (identical(id, missing_id)) {
          entity$descriptions <- NULL
        }

        entity
      }
    )

    expect_error(
      federation_item_preview(
        target_id = "Q2",
        match_metadata = TRUE
      ),
      "Item descriptions must be identical"
    )

    result <- federation_item_preview(target_id = "Q2")

    expect_identical(result$target_id, "Q2")
  }
})


# Mandatory and optional labels ------------------------------------------

test_that("missing source labels prevent item creation", {
  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_item_mock_get_entity(id)
      entity$labels <- NULL
      entity
    }
  )

  expect_error(
    federation_item_preview(),
    "Missing labels in language en"
  )
})

test_that("missing labels prevent only strict existing item matching", {
  for (missing_id in c("Q1", "Q2")) {
    local_mocked_bindings(
      wb_get_entity = function(id, ...) {
        entity <- federation_item_mock_get_entity(id)

        if (identical(id, missing_id)) {
          entity$labels <- NULL
        }

        entity
      }
    )

    expect_error(
      federation_item_preview(
        target_id = "Q2",
        match_metadata = TRUE
      ),
      "Missing labels in language en"
    )

    result <- federation_item_preview(target_id = "Q2")

    expect_identical(result$target_id, "Q2")
  }
})


# Bounded exchange -------------------------------------------------------

test_that("source assertions and aliases are not copied", {
  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_item_mock_get_entity(id)

      entity$aliases <- list(
        en = list(
          list(language = "en", value = "Alternative name")
        )
      )

      entity$claims <- list(
        P1 = list(
          list(
            mainsnak = list(
              datavalue = list(value = "Q100")
            )
          )
        )
      )

      entity
    }
  )

  result <- federation_item_preview()

  expect_null(result$creation$claims)
  expect_null(result$creation$aliases)
})
