test_that("entity-wide selects the required RDF statements", {
  profile_path <- system.file(
    "projections", "profiles", "entity-wide.nt",
    package = "wikibaser"
  )

  expect_true(file.exists(profile_path))
  rules <- readLines(profile_path, encoding = "UTF-8")

  triples <- c(
    "<https://example.org/data/Q1> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://schema.org/Dataset> .",
    "<https://example.org/data/Q1> <http://schema.org/about> <https://example.org/entity/Q1> .",
    '<https://example.org/entity/Q1> <http://www.w3.org/2000/01/rdf-schema#label> "Example"@en .',
    '<https://example.org/entity/Q1> <http://www.w3.org/2000/01/rdf-schema#label> "Example"@en-gb .',
    '<https://example.org/entity/Q1> <http://www.w3.org/2000/01/rdf-schema#label> "Példa"@hu .',
    '<https://example.org/entity/Q1> <http://www.w3.org/2000/01/rdf-schema#label> "Beispiel"@de .',
    '<https://example.org/entity/Q1> <http://schema.org/description> "An example item"@en .',
    '<https://example.org/entity/Q1> <http://www.w3.org/2004/02/skos/core#altLabel> "Sample"@en .',
    "<https://example.org/entity/P1> <http://wikiba.se/ontology#directClaim> <https://example.org/prop/direct/P1> .",
    "<https://example.org/entity/Q1> <https://example.org/prop/direct/P1> <https://example.org/entity/Q2> .",
    '<https://example.org/entity/P1> <http://www.w3.org/2000/01/rdf-schema#label> "instance of"@en .',
    '<https://example.org/entity/Q2> <http://www.w3.org/2000/01/rdf-schema#label> "human"@en .',
    '<https://example.org/entity/Q2> <http://schema.org/description> "Human being"@en .',
    '<https://example.org/entity/Q3> <http://www.w3.org/2000/01/rdf-schema#label> "Unrelated"@en .',
    "<https://example.org/entity/P2> <http://wikiba.se/ontology#directClaim> <https://example.org/prop/direct/P2> .",
    "<https://example.org/entity/Q1> <https://example.org/prop/direct/P1> <https://example.org/entity/Q2> ."
  )

  graph <- select_entity_graph(
    triples = triples, id = "Q1", rules = rules,
    language_codes = c("en", "hu", "nl")
  )

  expected <- triples[c(3:5, 7:12)]

  expect_type(graph, "character")
  expect_setequal(graph, expected)
  expect_length(graph, 9L)
  expect_true(all(graph %in% triples))
  expect_identical(graph, unique(graph))

  # Missing Dutch labels do not cause an error.
  expect_false(any(grepl("@nl", graph, fixed = TRUE)))

  # Unrestricted language selection retains German metadata.
  graph_all <- select_entity_graph(
    triples = triples, id = "Q1", rules = rules,
    language_codes = NULL
  )

  expect_setequal(graph_all, c(expected, triples[6]))

  # Selection does not depend on the ordering of source statements.
  graph_reversed <- select_entity_graph(
    triples = rev(triples), id = "Q1", rules = rules,
    language_codes = c("en", "hu", "nl")
  )

  expect_setequal(graph_reversed, graph)
})


test_that("language filtering preserves untagged RDF terms", {
  terms <- c(
    '"Example"@en',
    '"Example"@en-gb',
    '"Példa"@hu',
    '"Beispiel"@de',
    '"123456"',
    '"+1.96"^^<http://www.w3.org/2001/XMLSchema#decimal>',
    "<https://example.org/entity/Q2>"
  )

  expect_identical(
    graph_language_filter(terms, c("en", "hu", "nl")),
    c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE)
  )

  expect_identical(
    graph_language_filter(terms, NULL),
    rep(TRUE, length(terms))
  )

  expect_identical(
    graph_language_filter(terms, character()),
    c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE)
  )
})


test_that("entity graph arguments are validated before retrieval", {
  expect_error(
    wb_get_entity_graph("Q1", profile = "unknown"),
    class = "wikibaser_argument_error"
  )

  expect_error(
    wb_get_entity_graph("Q1", language_codes = NA_character_),
    class = "wikibaser_argument_error"
  )

  expect_error(
    wb_get_entity_graph("Q1", language_codes = 123),
    class = "wikibaser_argument_error"
  )

  expect_error(
    wb_get_entity_graph("Q1", language_codes = ""),
    class = "wikibaser_argument_error"
  )
})
