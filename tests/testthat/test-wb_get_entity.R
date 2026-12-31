# Parameter validation -----------------------------------------------------

test_that("wb_get_entity rejects invalid identifiers", {
  invalid_ids <- list(
    "", NA_character_, NULL, character(), 42,
    "Q0", "P0", "L0", "Q01", "L01",
    "q42", "l1", "invalid", "L1-F1", "L1-S1",
    c("Q42", "Q43")
  )

  for (id in invalid_ids) {
    expect_error(
      wb_get_entity(id),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("wb_get_entity rejects invalid local paths", {
  invalid_paths <- list(
    "", NA_character_, 42,
    tempfile(), c(tempdir(), tempdir())
  )

  for (path in invalid_paths) {
    expect_error(
      wb_get_entity("Q42", path = path),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("wb_get_entity rejects invalid retrieval options", {
  expect_error(wb_get_entity("Q42", as = "invalid"))
  expect_error(wb_get_entity("Q42", policy = "invalid"))

  expect_error(
    wb_get_entity("Q42", policy = "cache-only"),
    "requires an entity cache"
  )
})


# Local file retrieval -----------------------------------------------------

test_that("entities can be read directly from local JSON files", {
  path <- tempfile(tmpdir = tempdir())
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)

  fixture <- system.file(
    "extdata", "wikidata-cache", "Q42.json",
    package = "wikibaser",
    mustWork = TRUE
  )

  expect_true(file.copy(fixture, path))
  expect_false(file.exists(file.path(path, "cache.rds")))

  entity <- wb_get_entity("Q42", path = path)

  expect_type(entity, "list")
  expect_identical(entity$id, "Q42")
  expect_identical(entity$labels$mul$value, "Douglas Adams")

  json_file <- wb_get_entity("Q42", path = path, as = "json")
  on.exit(unlink(json_file), add = TRUE)

  expect_true(file.exists(json_file))
  expect_identical(
    readBin(json_file, "raw", n = file.info(json_file)$size),
    readBin(fixture, "raw", n = file.info(fixture)$size)
  )

  expect_error(
    wb_get_entity("Q999999", path = path),
    class = "wikibaser_entity_file_not_found"
  )
})


# Managed cache retrieval --------------------------------------------------

test_that("wb_get_entity retrieves a cached entity", {
  cache <- wb_entity_cache(
    path = system.file(
      "extdata", "wikidata-cache",
      package = "wikibaser",
      mustWork = TRUE
    ),
    max_age_hours = Inf
  )

  entity <- wb_get_entity(
    "Q42",
    cache = cache,
    policy = "cache-only"
  )

  expect_type(entity, "list")
  expect_identical(entity$id, "Q42")
  expect_identical(entity$type, "item")
  expect_identical(entity$labels$mul$value, "Douglas Adams")
})


test_that("wb_get_entity prefers a fresh cached response", {
  cache <- wb_entity_cache(
    path = system.file(
      "extdata", "wikidata-cache",
      package = "wikibaser",
      mustWork = TRUE
    ),
    max_age_hours = Inf
  )

  entity <- wb_get_entity("Q42", cache = cache)

  cached_entity <- wb_get_entity(
    "Q42",
    cache = cache,
    policy = "cache-only"
  )

  expect_identical(entity, cached_entity)
})


test_that("wb_get_entity reports a cache miss", {
  cache <- wb_entity_cache(path = tempfile())
  on.exit(unlink(cache$path, recursive = TRUE), add = TRUE)

  expect_error(
    wb_get_entity("Q42", cache = cache, policy = "cache-only"),
    class = "wikibaser_cache_miss"
  )
})


test_that("wb_get_entity warns about stale cached responses", {
  cache <- wb_entity_cache(
    path = tempfile(),
    max_age_hours = 0
  )
  on.exit(unlink(cache$path, recursive = TRUE), add = TRUE)

  fixture <- system.file(
    "extdata", "wikidata-cache", "Q42.json",
    package = "wikibaser",
    mustWork = TRUE
  )

  expect_true(file.copy(fixture, cache$path))

  expect_warning(
    entity <- wb_get_entity(
      "Q42",
      cache = cache,
      policy = "cache-only"
    ),
    class = "wikibaser_stale_cache"
  )

  expect_identical(entity$id, "Q42")
})


test_that("authenticated cache refresh requires a session", {
  cache <- wb_entity_cache(
    path = tempfile(),
    username = "test-user"
  )
  on.exit(unlink(cache$path, recursive = TRUE), add = TRUE)

  expect_error(
    wb_get_entity("Q42", cache = cache),
    "Refreshing an authenticated entity cache requires a session"
  )
})


test_that("wb_get_entity preserves managed cache JSON responses", {
  path <- system.file(
    "extdata", "wikidata-cache",
    package = "wikibaser",
    mustWork = TRUE
  )

  cache <- wb_entity_cache(
    path = path,
    max_age_hours = Inf
  )

  json_file <- wb_get_entity(
    "Q42",
    cache = cache,
    policy = "cache-only",
    as = "json"
  )
  on.exit(unlink(json_file), add = TRUE)

  fixture <- file.path(path, "Q42.json")

  expect_true(file.exists(json_file))
  expect_false(identical(json_file, fixture))

  expect_identical(
    readBin(json_file, "raw", n = file.info(json_file)$size),
    readBin(fixture, "raw", n = file.info(fixture)$size)
  )
})


# API retrieval ------------------------------------------------------------

test_that("wb_get_entity retrieves an item from the API", {
  fixture <- system.file(
    "extdata", "wikidata-cache", "Q42.json",
    package = "wikibaser",
    mustWork = TRUE
  )

  body <- readBin(fixture, "raw", n = file.info(fixture)$size)

  response <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "application/json"),
    body = body
  )

  httr2::local_mocked_responses(list(response))

  entity <- wb_get_entity("Q42", policy = "api-only")

  expect_type(entity, "list")
  expect_identical(entity$id, "Q42")
  expect_identical(entity$type, "item")
  expect_identical(entity$labels$mul$value, "Douglas Adams")
})


# Lexeme retrieval ---------------------------------------------------------

test_that("wb_get_entity retrieves a lexeme from the API", {
  body <- charToRaw(paste0(
    '{"entities":{"L1":{',
    '"id":"L1","type":"lexeme",',
    '"language":"Q1860","lexicalCategory":"Q1084",',
    '"lemmas":{"en":{"language":"en","value":"book"}},',
    '"claims":{},',
    '"forms":[{"id":"L1-F1",',
    '"representations":{"en":{"language":"en","value":"books"}},',
    '"grammaticalFeatures":["Q146786"],"claims":{}}],',
    '"senses":[{"id":"L1-S1",',
    '"glosses":{"en":{"language":"en","value":"written work"}},',
    '"claims":{}}]}},',
    '"success":1}'
  ))

  response <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "application/json"),
    body = body
  )

  httr2::local_mocked_responses(list(response))

  entity <- wb_get_entity("L1", policy = "api-only")

  expect_type(entity, "list")
  expect_identical(entity$id, "L1")
  expect_identical(entity$type, "lexeme")
  expect_identical(entity$language, "Q1860")
  expect_identical(entity$lexicalCategory, "Q1084")
  expect_identical(entity$lemmas$en$value, "book")
  expect_identical(entity$forms[[1]]$id, "L1-F1")
  expect_identical(
    entity$forms[[1]]$representations$en$value, "books"
  )
  expect_identical(
    entity$forms[[1]]$grammaticalFeatures[[1]], "Q146786"
  )
  expect_identical(entity$senses[[1]]$id, "L1-S1")
  expect_identical(
    entity$senses[[1]]$glosses$en$value, "written work"
  )
})


test_that("wb_get_entity reads a lexeme from a local JSON file", {
  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)

  body <- charToRaw(paste0(
    '{"entities":{"L1":{',
    '"id":"L1","type":"lexeme",',
    '"lemmas":{"en":{"language":"en","value":"book"}},',
    '"claims":{},"forms":[],"senses":[]}},',
    '"success":1}'
  ))

  writeBin(body, file.path(path, "L1.json"))

  entity <- wb_get_entity("L1", path = path)

  expect_identical(entity$id, "L1")
  expect_identical(entity$type, "lexeme")
  expect_identical(entity$lemmas$en$value, "book")

  json_file <- wb_get_entity("L1", path = path, as = "json")
  on.exit(unlink(json_file), add = TRUE)

  expect_true(file.exists(json_file))
  expect_identical(
    readBin(json_file, "raw", n = file.info(json_file)$size),
    body
  )
})


test_that("wb_get_entity retrieves and caches a lexeme", {
  cache <- wb_entity_cache(
    path = tempfile(),
    max_age_hours = Inf
  )
  on.exit(unlink(cache$path, recursive = TRUE), add = TRUE)

  body <- charToRaw(paste0(
    '{"entities":{"L1":{',
    '"id":"L1","type":"lexeme",',
    '"lemmas":{"en":{"language":"en","value":"book"}},',
    '"claims":{},"forms":[],"senses":[]}},',
    '"success":1}'
  ))

  response <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "application/json"),
    body = body
  )

  httr2::local_mocked_responses(list(response))

  entity <- wb_get_entity("L1", cache = cache)

  expect_identical(entity$id, "L1")
  expect_identical(entity$type, "lexeme")

  file <- file.path(cache$path, "L1.json")

  expect_true(file.exists(file))
  expect_identical(
    readBin(file, "raw", n = file.info(file)$size),
    body
  )

  cached_entity <- wb_get_entity(
    "L1",
    cache = cache, policy = "cache-only"
  )

  expect_identical(cached_entity, entity)
})
