# Fixtures ---------------------------------------------------------------

federation_property_fixture <- function(
  id,
  label = "instance of",
  description = "Class of which the subject is an instance.",
  datatype = "wikibase-item",
  claims = list()
) {
  list(
    id = id,
    type = "property",
    datatype = datatype,
    labels = list(
      en = list(language = "en", value = label)
    ),
    descriptions = list(
      en = list(language = "en", value = description)
    ),
    claims = claims
  )
}

federation_source_namespace <- "https://source.example/entity/"
federation_target_namespace <- "https://target.example/entity/"

federation_mock_get_entity <- function(id, ...) {
  switch(id,
    P31 = federation_property_fixture("P31"),
    P2 = federation_property_fixture("P2"),
    P3 = federation_property_fixture(
      "P3",
      label = "subclass of"
    ),
    P4 = federation_property_fixture(
      "P4",
      datatype = "string"
    ),
    P5 = federation_property_fixture(
      "P5",
      description = "A different description."
    ),
    P8 = federation_property_fixture(
      "P8",
      label = "equivalent property",
      datatype = "url"
    ),
    stop("Unexpected fixture identifier: ", id)
  )
}

federation_preview <- function(...) {
  jsonlite::fromJSON(
    wb_federate_property(
      source_id = "P31",
      source_namespace = federation_source_namespace,
      target_namespace = federation_target_namespace,
      target = "json",
      ...
    ),
    simplifyVector = FALSE
  )
}


# Identifier validation --------------------------------------------------

test_that("invalid source property identifiers are rejected", {
  expect_error(wb_federate_property(source_id = "Q42"))
  expect_error(wb_federate_property(source_id = "S1"))
  expect_error(wb_federate_property(source_id = "P0"))
})

test_that("invalid target property identifiers are rejected", {
  expect_error(federation_preview(target_id = "Q42"))
  expect_error(federation_preview(target_id = "R1"))
  expect_error(federation_preview(target_id = "S0"))
})

test_that("simulated identifiers are rejected for live federation", {
  expect_error(
    wb_federate_property(
      source_id = "P31",
      target_id = "S1",
      target = "wikibase"
    )
  )
})


# Simulated property creation --------------------------------------------

test_that("new simulated properties receive a default SID", {
  local_mocked_bindings(
    wb_get_entity = federation_mock_get_entity
  )

  result <- federation_preview()

  expect_identical(result$source_id, "P31")
  expect_identical(result$target_id, "S1")
  expect_true(result$simulated)
})

test_that("explicit simulated identifiers are preserved", {
  local_mocked_bindings(
    wb_get_entity = federation_mock_get_entity
  )

  result <- federation_preview(target_id = "S42")

  expect_identical(result$target_id, "S42")
  expect_identical(
    result$target_uri,
    paste0(federation_target_namespace, "S42")
  )
  expect_true(result$simulated)
})

test_that("lowercase simulated identifiers are normalised", {
  local_mocked_bindings(
    wb_get_entity = federation_mock_get_entity
  )

  result <- federation_preview(target_id = "s42")

  expect_identical(result$target_id, "S42")
})


# Descriptive metadata ---------------------------------------------------

test_that("simulated properties preserve descriptive metadata", {
  local_mocked_bindings(
    wb_get_entity = federation_mock_get_entity
  )

  result <- federation_preview()

  expect_identical(result$datatype, "wikibase-item")
  expect_identical(result$creation$datatype, "wikibase-item")

  expect_identical(
    result$creation$labels$en$value,
    "instance of"
  )

  expect_identical(
    result$creation$descriptions$en$value,
    "Class of which the subject is an instance."
  )
})

test_that("missing required languages are rejected", {
  local_mocked_bindings(
    wb_get_entity = federation_mock_get_entity
  )

  expect_error(
    federation_preview(match_languages = c("en", "nl")),
    "Missing labels"
  )
})


# Simulated equivalence statements ---------------------------------------

test_that("simulated statements reference the correct SID", {
  local_mocked_bindings(
    wb_get_entity = federation_mock_get_entity
  )

  result <- federation_preview(
    target_id = "S42",
    equivalence_target_pid = "P8"
  )

  statement <- result$target_statement$statement

  expect_identical(result$target_statement$status, "simulated")
  expect_identical(statement$entity, "S42")
  expect_identical(statement$property, "P8")
  expect_identical(statement$snaktype, "value")

  expect_identical(
    jsonlite::fromJSON(statement$value),
    paste0(federation_source_namespace, "P31")
  )
})

test_that("reciprocal previews reference the simulated target", {
  local_mocked_bindings(
    wb_get_entity = federation_mock_get_entity
  )

  result <- federation_preview(
    target_id = "S42",
    equivalence_source_pid = "P8",
    equivalence_target_pid = "P8"
  )

  expect_identical(result$source_statement$status, "proposed")

  expect_identical(
    jsonlite::fromJSON(result$source_statement$statement$value),
    paste0(federation_target_namespace, "S42")
  )
})


# Existing property federation -------------------------------------------

test_that("compatible existing properties can be federated", {
  local_mocked_bindings(
    wb_get_entity = federation_mock_get_entity
  )

  result <- federation_preview(
    target_id = "P2",
    equivalence_target_pid = "P8"
  )

  expect_identical(result$target_id, "P2")
  expect_false(result$simulated)
  expect_identical(result$target_statement$status, "proposed")
})


# Semantic profile validation --------------------------------------------

test_that("different property labels are rejected", {
  local_mocked_bindings(
    wb_get_entity = federation_mock_get_entity
  )

  expect_error(
    federation_preview(target_id = "P3"),
    "Property labels must be identical"
  )
})

test_that("different property datatypes are rejected", {
  local_mocked_bindings(
    wb_get_entity = federation_mock_get_entity
  )

  expect_error(
    federation_preview(target_id = "P4"),
    "Property datatypes must be identical"
  )
})

test_that("different property descriptions are rejected", {
  local_mocked_bindings(
    wb_get_entity = federation_mock_get_entity
  )

  expect_error(
    federation_preview(target_id = "P5"),
    "Property descriptions must be identical"
  )
})

test_that("unsupported semantic relationships are rejected", {
  expect_error(
    federation_preview(
      property_relationship = "rdfs:subPropertyOf"
    ),
    "Only owl:equivalentProperty"
  )
})

test_that("equivalence properties must have URL datatype", {
  local_mocked_bindings(
    wb_get_entity = federation_mock_get_entity
  )

  expect_error(
    federation_preview(
      target_id = "P2",
      equivalence_target_pid = "P4"
    ),
    "must have URL datatype"
  )
})


# Existing equivalence statements ----------------------------------------

test_that("existing equivalence statements are not recreated", {
  existing_claim <- list(
    id = "P2$fixture",
    rank = "normal",
    mainsnak = list(
      datavalue = list(
        value = paste0(federation_source_namespace, "P31")
      )
    )
  )

  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_mock_get_entity(id)

      if (identical(id, "P2")) {
        entity$claims <- list(P8 = list(existing_claim))
      }

      entity
    }
  )

  result <- federation_preview(
    target_id = "P2",
    equivalence_target_pid = "P8"
  )

  expect_identical(result$target_statement$status, "existing")

  expect_identical(
    result$target_statement$statement$id,
    "P2$fixture"
  )
})


# Batch composition ------------------------------------------------------

test_that("independent previews preserve distinct simulated identifiers", {
  local_mocked_bindings(
    wb_get_entity = federation_mock_get_entity
  )

  target_ids <- paste0("S", seq_len(3))

  results <- lapply(target_ids, function(id) {
    federation_preview(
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

test_that("federation previews can be written to JSON files", {
  local_mocked_bindings(
    wb_get_entity = federation_mock_get_entity
  )

  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)

  result <- federation_preview(
    target_id = "S42",
    path = path
  )

  expect_true(file.exists(path))

  expect_identical(
    jsonlite::fromJSON(path, simplifyVector = FALSE),
    result
  )
})


# Optional descriptions --------------------------------------------------

test_that("new properties can be created without descriptions", {
  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_mock_get_entity(id)
      entity$descriptions <- NULL
      entity
    }
  )

  result <- federation_preview()

  expect_identical(result$creation$labels$en$value, "instance of")
  expect_null(result$creation$descriptions)
  expect_identical(result$creation$datatype, "wikibase-item")
})


test_that("new properties preserve only available descriptions", {
  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_mock_get_entity(id)

      entity$labels$nl <- list(
        language = "nl",
        value = "instantie van"
      )

      entity
    }
  )

  result <- federation_preview(
    match_languages = c("en", "nl")
  )

  expect_named(result$creation$labels, c("en", "nl"))
  expect_named(result$creation$descriptions, "en")
  expect_identical(
    result$creation$descriptions$en$value,
    "Class of which the subject is an instance."
  )
  expect_null(result$creation$descriptions$nl)
})


test_that("existing properties may both lack descriptions", {
  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_mock_get_entity(id)
      entity$descriptions <- NULL
      entity
    }
  )

  result <- federation_preview(
    target_id = "P2",
    equivalence_target_pid = "P8"
  )

  expect_identical(result$target_id, "P2")
  expect_false(result$simulated)
  expect_identical(result$target_statement$status, "proposed")
})


test_that("a missing source description prevents strict matching", {
  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_mock_get_entity(id)

      if (identical(id, "P31")) {
        entity$descriptions <- NULL
      }

      entity
    }
  )

  expect_error(
    federation_preview(target_id = "P2"),
    "Property descriptions must be identical",
    class = "rlang_error"
  )
})


test_that("a missing target description prevents strict matching", {
  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_mock_get_entity(id)

      if (identical(id, "P2")) {
        entity$descriptions <- NULL
      }

      entity
    }
  )

  expect_error(
    federation_preview(target_id = "P2"),
    "Property descriptions must be identical",
    class = "rlang_error"
  )
})


# Mandatory labels --------------------------------------------------------

test_that("missing source labels prevent property creation", {
  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_mock_get_entity(id)
      entity$labels <- NULL
      entity
    }
  )

  expect_error(
    federation_preview(),
    "Missing labels in language en",
    class = "rlang_error"
  )
})


test_that("missing target labels prevent property federation", {
  local_mocked_bindings(
    wb_get_entity = function(id, ...) {
      entity <- federation_mock_get_entity(id)

      if (identical(id, "P2")) {
        entity$labels <- NULL
      }

      entity
    }
  )

  expect_error(
    federation_preview(target_id = "P2"),
    "Missing labels in language en",
    class = "rlang_error"
  )
})
