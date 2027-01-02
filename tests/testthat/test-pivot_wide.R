read_rdf_fixture <- function(id) {
  readLines(
    system.file(
      "extdata", "wikidata-rdf", paste0(id, ".nt"),
      package = "wikibaser", mustWork = TRUE
    ),
    encoding = "UTF-8", warn = FALSE
  )
}


# Entity projection --------------------------------------------------------

test_that("pivot_wide projects a Wikidata item into a dataset_df", {
  graph <- read_rdf_fixture("Q42")
  result <- pivot_wide(graph, id = "Q42")

  expect_s3_class(result, "dataset_df")
  expect_equal(nrow(result), 1L)
  expect_identical(dataset::as_character(result$rowid), "Q42")
  expect_identical(
    dataset::as_character(result$label_en), "Douglas Adams"
  )
  expect_identical(dataset::as_character(result$P31), "human")

  expect_identical(
    names(result)[1:4],
    c("rowid", "label_en", "description_en", "alias_en")
  )

  expect_false(as.logical(anyDuplicated(names(result))))
})


test_that("pivot_wide preserves multilingual entity metadata", {
  graph <- read_rdf_fixture("Q5")

  result <- pivot_wide(
    graph,
    id = "Q5", language_codes = c("en", "hu", "nl")
  )

  expect_identical(dataset::as_character(result$label_en), "human")
  expect_identical(dataset::as_character(result$label_hu), "ember")
  expect_identical(dataset::as_character(result$label_nl), "mens")

  expect_identical(
    names(result)[1:10],
    c(
      "rowid",
      "label_en", "description_en", "alias_en",
      "label_hu", "description_hu", "alias_hu",
      "label_nl", "description_nl", "alias_nl"
    )
  )

  expect_identical(
    dataset::as_character(result$description_nl),
    "soort uit het geslacht Homo"
  )
})


test_that("pivot_wide represents missing language metadata as NA", {
  graph <- read_rdf_fixture("Q42")

  result <- pivot_wide(
    graph,
    id = "Q42", language_codes = c("en", "ja")
  )

  expect_identical(
    dataset::as_character(result$label_ja), NA_character_
  )
  expect_identical(
    dataset::as_character(result$description_ja), NA_character_
  )
  expect_identical(
    dataset::as_character(result$alias_ja), NA_character_
  )
})


# Variable metadata --------------------------------------------------------

test_that("pivot_wide preserves variable labels and semantic concepts", {
  graph <- read_rdf_fixture("Q42")
  result <- pivot_wide(graph, id = "Q42")

  expect_identical(dataset::var_label(result$rowid), "Wikibase QID")
  expect_identical(dataset::var_label(result$label_en), "en label")
  expect_identical(dataset::var_label(result$P31), "instance of")

  expect_identical(
    dataset::var_concept(result$label_en),
    "http://www.w3.org/2000/01/rdf-schema#label"
  )
  expect_identical(
    dataset::var_concept(result$description_en),
    "http://schema.org/description"
  )
  expect_identical(
    dataset::var_concept(result$alias_en),
    "http://www.w3.org/2004/02/skos/core#altLabel"
  )
  expect_identical(
    dataset::var_concept(result$P31),
    "http://www.wikidata.org/entity/P31"
  )
})


test_that("pivot_wide preserves repository-scoped entity identifiers", {
  graph <- read_rdf_fixture("Q42")
  result <- pivot_wide(graph, id = "Q42")

  expect_identical(
    dataset::var_namespace(result$rowid),
    "http://www.wikidata.org/entity/"
  )

  expect_identical(
    paste0(
      dataset::var_namespace(result$rowid),
      dataset::as_character(result$rowid)
    ),
    "http://www.wikidata.org/entity/Q42"
  )

  expect_null(dataset::var_namespace(result$P31))
})


# Multiple entities --------------------------------------------------------

test_that("pivot_wide combines items in the requested order", {
  graph <- c(read_rdf_fixture("Q42"), read_rdf_fixture("Q5"))

  result <- pivot_wide(graph, id = c("Q5", "Q42"))

  expect_equal(nrow(result), 2L)
  expect_identical(
    dataset::as_character(result$rowid), c("Q5", "Q42")
  )
  expect_identical(
    dataset::as_character(result$label_en),
    c("human", "Douglas Adams")
  )
})


test_that("pivot_wide combines property columns across entities", {
  q42 <- read_rdf_fixture("Q42")
  q5 <- read_rdf_fixture("Q5")

  a <- pivot_wide(q42, id = "Q42")
  b <- pivot_wide(q5, id = "Q5")

  result <- pivot_wide(c(q42, q5), id = c("Q42", "Q5"))

  expect_setequal(names(result), union(names(a), names(b)))

  only_q42 <- setdiff(names(a), names(b))
  only_q5 <- setdiff(names(b), names(a))

  expect_true(length(only_q42) > 0L)
  expect_true(length(only_q5) > 0L)

  expect_true(all(vapply(only_q42, function(column) {
    is.na(dataset::as_character(result[[column]])[2])
  }, logical(1))))

  expect_true(all(vapply(only_q5, function(column) {
    is.na(dataset::as_character(result[[column]])[1])
  }, logical(1))))
})


test_that("pivot_wide orders property identifiers numerically", {
  graph <- c(read_rdf_fixture("Q42"), read_rdf_fixture("Q5"))
  result <- pivot_wide(graph, id = c("Q42", "Q5"))

  pids <- grep("^P[0-9]+$", names(result), value = TRUE)
  numbers <- as.integer(sub("^P", "", pids))

  expect_identical(numbers, sort(numbers))
})


# Multiple values ----------------------------------------------------------

test_that("pivot_wide uses the requested separator", {
  graph <- read_rdf_fixture("Q5")

  a <- pivot_wide(graph, id = "Q5", separator = "|")
  b <- pivot_wide(graph, id = "Q5", separator = "; ")

  aliases <- dataset::as_character(a$alias_en)

  expect_true(grepl("|", aliases, fixed = TRUE))

  expect_identical(
    dataset::as_character(b$alias_en),
    gsub("|", "; ", aliases, fixed = TRUE)
  )

  expect_identical(
    dataset::as_character(b$P279),
    gsub(
      "|", "; ", dataset::as_character(a$P279),
      fixed = TRUE
    )
  )
})


test_that("pivot_wide ignores duplicate RDF statements", {
  graph <- read_rdf_fixture("Q42")

  a <- pivot_wide(graph, id = "Q42", as = "tibble")
  b <- pivot_wide(c(graph, graph), id = "Q42", as = "tibble")

  expect_identical(a, b)
})


# Entity types -------------------------------------------------------------

test_that("pivot_wide supports property entities", {
  graph <- c(read_rdf_fixture("P31"), read_rdf_fixture("P279"))

  result <- pivot_wide(graph, id = c("P31", "P279"))

  expect_s3_class(result, "dataset_df")
  expect_equal(nrow(result), 2L)
  expect_identical(
    dataset::as_character(result$rowid), c("P31", "P279")
  )
  expect_identical(
    dataset::as_character(result$label_en),
    c("instance of", "subclass of")
  )
  expect_identical(dataset::var_label(result$rowid), "Wikibase PID")
})


test_that("pivot_wide supports lexeme entities", {
  graph <- c(read_rdf_fixture("L1"), read_rdf_fixture("L2"))

  result <- pivot_wide(graph, id = c("L1", "L2"))

  expect_s3_class(result, "dataset_df")
  expect_equal(nrow(result), 2L)
  expect_identical(
    dataset::as_character(result$rowid), c("L1", "L2")
  )
  expect_identical(dataset::var_label(result$rowid), "Wikibase LID")
  expect_identical(
    dataset::var_namespace(result$rowid),
    "http://www.wikidata.org/entity/"
  )
})


# Bibliographic metadata ---------------------------------------------------

test_that("pivot_wide supplies default bibliographic metadata", {
  graph <- read_rdf_fixture("Q42")
  result <- pivot_wide(graph, id = "Q42")

  expect_identical(
    dataset::dataset_title(result), "Wikibase entity projection"
  )
  expect_identical(
    dataset::creator(result),
    utils::person(family = "Wikidata contributors", role = "cre")
  )
  expect_identical(
    dataset::publication_year(result), format(Sys.Date(), "%Y")
  )
})


test_that("pivot_wide preserves explicit creator and curator roles", {
  graph <- read_rdf_fixture("Q42")

  author <- utils::person(
    family = "Wikidata contributors", role = "cre"
  )
  curator <- utils::person(
    "Jane", "Doe",
    role = c("ctb", "cur")
  )

  result <- pivot_wide(
    graph,
    id = "Q42",
    dataset_title = "Douglas Adams: Wikidata entity projection",
    data_creator = author,
    data_curator = curator
  )

  expect_identical(
    dataset::dataset_title(result),
    "Douglas Adams: Wikidata entity projection"
  )
  expect_identical(dataset::creator(result), author)
  expect_identical(dataset::contributor(result), curator)
  expect_identical(
    dataset::get_bibentry(result)$author, c(author, curator)
  )
})


# Output representations ---------------------------------------------------

test_that("pivot_wide returns a tibble with a variable-label row", {
  graph <- read_rdf_fixture("Q42")
  result <- pivot_wide(graph, id = "Q42", as = "tibble")

  expect_s3_class(result, "tbl_df")
  expect_false(inherits(result, "dataset_df"))
  expect_equal(nrow(result), 2L)

  expect_identical(result$QID, c("QID", "Q42"))
  expect_identical(result$label_en, c("en label", "Douglas Adams"))
  expect_identical(result$P31, c("instance of", "human"))

  expect_true(all(vapply(result, is.character, logical(1))))
  expect_null(attr(result, "dataset_bibentry"))
})


test_that("pivot_wide returns a plain data.frame", {
  graph <- read_rdf_fixture("Q42")

  a <- pivot_wide(graph, id = "Q42", as = "tibble")
  b <- pivot_wide(graph, id = "Q42", as = "data.frame")

  expect_identical(class(b), "data.frame")
  expect_identical(b, as.data.frame(a))
  expect_true(all(vapply(b, is.character, logical(1))))
})


test_that("pivot_wide dataset columns retain character values", {
  graph <- read_rdf_fixture("Q42")
  result <- pivot_wide(graph, id = "Q42")

  plain <- dataset::as_tibble(result)

  expect_s3_class(plain, "tbl_df")
  expect_equal(nrow(plain), 1L)
  expect_true(all(vapply(plain, is.character, logical(1))))
  expect_identical(plain$rowid, "Q42")
  expect_identical(plain$P31, "human")
})


# Argument validation ------------------------------------------------------

test_that("pivot_wide rejects invalid or duplicate identifiers", {
  graph <- read_rdf_fixture("Q42")

  invalid_ids <- list(
    NULL, character(), NA_character_, 42, "",
    "Q0", "Q01", "q42", "Q-1", "R42",
    c("Q42", "Q42"), c("Q42", "P31")
  )

  for (id in invalid_ids) {
    expect_error(
      pivot_wide(graph, id = id),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("pivot_wide rejects invalid language codes", {
  graph <- read_rdf_fixture("Q42")

  invalid_languages <- list(
    NULL, character(), NA_character_, 42, "",
    "en_US", "en--gb"
  )

  for (language in invalid_languages) {
    expect_error(
      pivot_wide(graph, id = "Q42", language_codes = language),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("pivot_wide rejects invalid separators", {
  graph <- read_rdf_fixture("Q42")

  invalid_separators <- list(
    NULL, character(), NA_character_, 42, "", c("|", ";")
  )

  for (separator in invalid_separators) {
    expect_error(
      pivot_wide(graph, id = "Q42", separator = separator),
      class = "wikibaser_argument_error"
    )
  }
})


test_that("pivot_wide validates bibliographic arguments", {
  graph <- read_rdf_fixture("Q42")

  invalid_titles <- list(
    character(), NA_character_, 42, "", " ", c("A", "B")
  )

  for (title in invalid_titles) {
    expect_error(
      pivot_wide(graph, id = "Q42", dataset_title = title),
      class = "wikibaser_argument_error"
    )
  }

  expect_error(
    pivot_wide(graph, id = "Q42", data_creator = "Jane Doe"),
    class = "wikibaser_argument_error"
  )

  expect_error(
    pivot_wide(graph, id = "Q42", data_curator = "Jane Doe"),
    class = "wikibaser_argument_error"
  )
})

test_that("pivot_wide rejects unsupported output representations", {
  graph <- read_rdf_fixture("Q42")

  expect_error(pivot_wide(graph, id = "Q42", as = "matrix"))
})

test_that("pivot_wide rejects missing root entities", {
  graph <- read_rdf_fixture("Q42")

  expect_error(
    pivot_wide(graph, id = "Q999999999"),
    "Could not unambiguously identify entity"
  )
})
