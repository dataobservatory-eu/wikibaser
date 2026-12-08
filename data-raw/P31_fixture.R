## code to prepare `P31_fixture` dataset goes here

p31_json <- wb_get_entity("P31", as = "json")

response <- jsonlite::fromJSON(
  p31_json,
  simplifyVector = FALSE
)

languages <- c("en", "hu", "nl", "de")
entity <- response$entities$P31

for (field in c("labels", "descriptions", "aliases")) {
  selected <- intersect(languages, names(entity[[field]]))
  entity[[field]] <- entity[[field]][selected]
}

# Retain a small selection of statement properties.
selected <- intersect(c("P31", "P1629", "P1855"), names(entity$claims))
entity$claims <- entity$claims[selected]

response$entities$P31 <- entity

jsonlite::write_json(
  response,
  path = "inst/extdata/wikidata-cache/P31.json",
  auto_unbox = TRUE, pretty = TRUE
)
