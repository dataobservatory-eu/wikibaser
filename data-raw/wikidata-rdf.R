fixture_dir <- "inst/extdata/wikidata-rdf"

dir.create(fixture_dir, recursive = TRUE, showWarnings = FALSE)

ids <- c("Q42", "Q5", "P31", "P279", "L1", "L2")

for (id in ids) {
  graph <- wb_get_entity_graph(
    id = id,
    profile = "entity-wide",
    language_codes = c("en", "hu", "nl")
  )
  
  path <- file.path(fixture_dir, paste0(id, ".nt.gz"))
  con <- gzfile(path, open = "wb", compression = 9)
  writeLines(
    enc2utf8(graph),
    con = file.path(fixture_dir, paste0(id, ".nt")),
    useBytes = TRUE
  )
  close(con)
}

files <- list.files(fixture_dir, full.names = TRUE)

data.frame(
  file = basename(files),
  size_kb = round(file.size(files) / 1024, 1)
)
