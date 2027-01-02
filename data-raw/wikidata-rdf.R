fixture_dir <- "inst/extdata/wikidata-rdf"

dir.create(fixture_dir, recursive = TRUE, showWarnings = FALSE)

ids <- c(
  "Q42", "Q5", "P31", "P279", "P5137",
  "L3080", "L625305", "L1458387"
)

for (id in ids) {
  graph <- wb_get_entity_graph(
    id = id,
    profile = "entity-wide",
    language_codes = c("en", "hu", "nl")
  )
  
  writeLines(
    enc2utf8(graph),
    con = file.path(fixture_dir, paste0(id, ".nt")),
    useBytes = TRUE
  )
}

# Remove obsolete lexeme fixtures and compressed files.
unlink(file.path(fixture_dir, c("L1.nt", "L2.nt")))
unlink(list.files(fixture_dir, "\\.nt\\.gz$", full.names = TRUE))

files <- list.files(fixture_dir, full.names = TRUE)

data.frame(
  file = basename(files),
  size_kb = round(file.size(files) / 1024, 1)
)