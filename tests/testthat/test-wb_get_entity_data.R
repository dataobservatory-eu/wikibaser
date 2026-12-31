# Parameter validation -----------------------------------------------------

test_that("wb_get_entity_data rejects invalid entity identifiers", {
  invalid_ids <- list(
    NULL, character(), NA_character_, 42, "",
    "Q0", "P0", "L0", "Q01", "Q-1", "Q1.5",
    "q42", "R1", "S1", "L1-F1", "L1-S1",
    c("Q1", "Q2")
  )

  for (id in invalid_ids) {
    expect_error(
      wb_get_entity_data(id = id),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("wb_get_entity_data rejects invalid formats", {
  invalid_formats <- list(
    character(), NA_character_, 42, "",
    "csv", "xlsx", "html", "xml",
    c("ttl", "json")
  )

  for (format in invalid_formats) {
    expect_error(
      wb_get_entity_data("Q42", format = format)
    )
  }
})


test_that("wb_get_entity_data rejects invalid destination directories", {
  invalid_paths <- list(
    NULL, character(), NA_character_, 42, "",
    tempfile(), c(tempdir(), tempdir())
  )

  for (path in invalid_paths) {
    expect_error(
      wb_get_entity_data("Q42", path = path),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("wb_get_entity_data rejects a file as destination directory", {
  file <- tempfile()
  file.create(file)
  on.exit(unlink(file), add = TRUE)

  expect_error(
    wb_get_entity_data("Q42", path = file),
    class = "wikibaser_argument_error"
  )
})


test_that("wb_get_entity_data rejects an invalid session", {
  expect_error(
    wb_get_entity_data("Q42", session = list()),
    class = "wikibaser_invalid_session"
  )
})


test_that("wb_get_entity_data rejects invalid API URLs", {
  invalid_urls <- list(
    character(), NA_character_, 42, "",
    "https://www.wikidata.org",
    "https://www.wikidata.org/w/index.php",
    c(
      "https://www.wikidata.org/w/api.php",
      "https://reprexbase.eu/fu/api.php"
    )
  )

  for (url in invalid_urls) {
    expect_error(
      wb_get_entity_data("Q42", url = url),
      class = "wikibaser_api_url_error"
    )
  }
})


# Native file retrieval ----------------------------------------------------

test_that("wb_get_entity_data saves the original N-Triples response", {
  body <- charToRaw(paste0(
    "<http://www.wikidata.org/entity/Q42> ",
    "<http://www.w3.org/2000/01/rdf-schema#label> ",
    '"Douglas Adams"@en .\n'
  ))

  response <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "application/n-triples"),
    body = body
  )

  httr2::local_mocked_responses(list(response))

  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)

  file <- wb_get_entity_data("Q42", format = "nt", path = path)

  expect_identical(file, file.path(path, "Q42.nt"))
  expect_true(file.exists(file))
  expect_identical(
    readBin(file, "raw", n = file.info(file)$size),
    body
  )
})

# Serialisation formats ----------------------------------------------------

test_that("wb_get_entity_data supports all native serialisations", {
  media_types <- c(
    ttl = "text/turtle",
    nt = "application/n-triples",
    n3 = "text/n3",
    rdf = "application/rdf+xml",
    jsonld = "application/ld+json",
    json = "application/json"
  )

  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)

  for (format in names(media_types)) {
    body <- charToRaw(paste("Original response:", format))

    response <- httr2::response(
      status_code = 200L,
      headers = list("Content-Type" = media_types[[format]]),
      body = body
    )

    httr2::local_mocked_responses(list(response))

    file <- wb_get_entity_data("Q42", format = format, path = path)

    expect_identical(file, file.path(path, paste0("Q42.", format)))
    expect_true(file.exists(file))
    expect_identical(
      readBin(file, "raw", n = file.info(file)$size),
      body
    )
  }
})

# Entity types -------------------------------------------------------------

test_that("wb_get_entity_data supports items, properties and lexemes", {
  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)

  for (id in c("Q42", "P31", "L1")) {
    body <- charToRaw(paste("Original response:", id))

    response <- httr2::response(
      status_code = 200L,
      headers = list("Content-Type" = "application/n-triples"),
      body = body
    )

    httr2::local_mocked_responses(list(response))

    file <- wb_get_entity_data(id, format = "nt", path = path)

    expect_identical(file, file.path(path, paste0(id, ".nt")))
    expect_true(file.exists(file))
    expect_identical(
      readBin(file, "raw", n = file.info(file)$size),
      body
    )
  }
})

# Response validation ------------------------------------------------------

test_that("wb_get_entity_data rejects unexpected media types", {
  response <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "text/html"),
    body = charToRaw("<html>Unexpected response</html>")
  )

  httr2::local_mocked_responses(list(response))

  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)

  expect_error(
    wb_get_entity_data("Q42", format = "nt", path = path),
    class = "wikibaser_http_error"
  )

  expect_false(file.exists(file.path(path, "Q42.nt")))
})


test_that("wb_get_entity_data accepts plain text N-Triples responses", {
  body <- charToRaw("# N-Triples response\n")

  response <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "text/plain"),
    body = body
  )

  httr2::local_mocked_responses(list(response))

  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)

  file <- wb_get_entity_data("Q42", format = "nt", path = path)

  expect_true(file.exists(file))
  expect_identical(
    readBin(file, "raw", n = file.info(file)$size),
    body
  )
})


test_that("wb_get_entity_data reports HTTP errors", {
  response <- httr2::response(
    status_code = 404L,
    headers = list("Content-Type" = "text/plain"),
    body = charToRaw("Entity not found")
  )

  httr2::local_mocked_responses(list(response))

  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)

  expect_error(
    wb_get_entity_data("Q42", format = "nt", path = path),
    class = "httr2_http_404"
  )

  expect_false(file.exists(file.path(path, "Q42.nt")))
})


test_that("wb_get_entity_data preserves existing files on failure", {
  response <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "text/html"),
    body = charToRaw("<html>Unexpected response</html>")
  )

  httr2::local_mocked_responses(list(response))

  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)

  file <- file.path(path, "Q42.nt")
  original <- charToRaw("# Previously retrieved response\n")
  writeBin(original, file)

  expect_error(
    wb_get_entity_data("Q42", format = "nt", path = path),
    class = "wikibaser_http_error"
  )

  expect_identical(
    readBin(file, "raw", n = file.info(file)$size),
    original
  )
})

# File replacement --------------------------------------------------------

test_that("wb_get_entity_data replaces existing files on success", {
  body <- charToRaw("# Updated N-Triples response\n")

  response <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "application/n-triples"),
    body = body
  )

  httr2::local_mocked_responses(list(response))

  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)

  file <- file.path(path, "Q42.nt")
  writeBin(charToRaw("# Previous response\n"), file)

  result <- wb_get_entity_data("Q42", format = "nt", path = path)

  expect_identical(result, file)
  expect_identical(
    readBin(file, "raw", n = file.info(file)$size),
    body
  )
})


# Authenticated retrieval --------------------------------------------------

test_that("wb_get_entity_data supports authenticated sessions", {
  url <- "https://example.org/w/api.php"

  session <- structure(
    list(
      request = httr2::request(url),
      csrf_token = "test-token",
      username = "TestUser",
      url = url,
      cookie_file = tempfile()
    ),
    class = c("wikibase_session", "list")
  )

  body <- charToRaw("# Authenticated N-Triples response\n")

  response <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "application/n-triples"),
    body = body
  )

  httr2::local_mocked_responses(list(response))

  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)

  file <- wb_get_entity_data(
    "Q42",
    session = session, format = "nt", path = path
  )

  expect_identical(file, file.path(path, "Q42.nt"))
  expect_true(file.exists(file))
  expect_identical(
    readBin(file, "raw", n = file.info(file)$size),
    body
  )
})

# Repository consistency ---------------------------------------------------

test_that("wb_get_entity_data rejects conflicting repository URLs", {
  url <- "https://example.org/w/api.php"

  session <- structure(
    list(
      request = httr2::request(url),
      csrf_token = "test-token",
      username = "TestUser",
      url = url,
      cookie_file = tempfile()
    ),
    class = c("wikibase_session", "list")
  )

  expect_error(
    wb_get_entity_data(
      "Q42",
      session = session,
      url = "https://other.example.org/w/api.php"
    )
  )
})
