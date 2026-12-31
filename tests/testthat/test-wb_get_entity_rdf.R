devtools::load_all()

# Entity retrieval ---------------------------------------------------------

q42 <- wb_get_entity_rdf("Q42")
q5 <- wb_get_entity_rdf("Q5")
p31 <- wb_get_entity_rdf("P31")
p279 <- wb_get_entity_rdf("P279")
l1 <- wb_get_entity_rdf("L1")
l2 <- wb_get_entity_rdf("L2")


# Log file -----------------------------------------------------------------

log_file <- file.path(getwd(), "wikibase-rdf-experiment.log")

sections <- list(
  "Q42 - Douglas Adams" = q42,
  "Q5 - human" = q5,
  "P31 - instance of" = p31,
  "P279 - subclass of" = p279,
  "L1 - lexeme" = l1,
  "L2 - lexeme" = l2,
  "Q42 - statement ranks" =
    grep("wikiba.se/ontology#rank>", q42, value = TRUE),
  "Q42 - best ranks" =
    grep("wikiba.se/ontology#BestRank>", q42, value = TRUE),
  "Q42 - direct assertions" =
    grep("/prop/direct/", q42, value = TRUE),
  "Q42 - full statement predicates" =
    grep("/prop/statement/", q42, value = TRUE),
  "L1 - OntoLex structures" =
    grep("ontolex", l1, value = TRUE),
  "L2 - OntoLex structures" =
    grep("ontolex", l2, value = TRUE)
)

log_lines <- c(
  "Wikibase RDF retrieval experiment",
  paste("Retrieved:", Sys.time()),
  "",
  "Summary",
  paste(names(sections), lengths(sections), sep = ": "),
  ""
)

for (section in names(sections)) {
  log_lines <- c(
    log_lines,
    strrep("=", 80),
    section,
    paste("Triples:", length(sections[[section]])),
    strrep("=", 80),
    "",
    sections[[section]],
    ""
  )
}

writeLines(enc2utf8(log_lines), log_file, useBytes = TRUE)

message("Log saved to: ", log_file)

file.edit(log_file)
