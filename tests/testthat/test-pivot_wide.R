devtools::document()
devtools::load_all()

people <- c(
  utils::person(
    family = "Wikidata contributors",
    role = "cre"
  ),
  utils::person(
    given = "Daniel",
    family = "Antal",
    role = c("ctb", "cur")
  )
)

graph <- wb_get_entity_graph(
  id = "Q255",
  language_codes = c("en", "hu", "nl")
)

beethoven <- pivot_wide(
  graph = graph,
  id = "Q255",
  language_codes = c("en", "hu", "nl"),
  dataset_title = "Ludwig van Beethoven: Wikidata entity projection",
  data_creator = person(
    family = "Wikidata contributors",
    role = "cre"
  ),
  data_curator = person(
    given = "Daniel",
    family = "Antal",
    role = c("ctb", "cur")
  )
)

beethoven

# Bibliographic metadata ------------------------------------------

dataset::dataset_title(beethoven)
dataset::creator(beethoven)
dataset::contributor(beethoven)
dataset::publication_year(beethoven)
dataset::get_bibentry(beethoven)

# Variable labels ------------------------------------------------

dataset::var_label(beethoven$rowid)
dataset::var_label(beethoven$label_en)
dataset::var_label(beethoven$P31)
dataset::var_label(beethoven$P106)
dataset::var_label(beethoven$P569)

head(dataset::var_label(beethoven, unlist = TRUE), 20)

# Semantic concepts ----------------------------------------------

dataset::var_concept(beethoven$label_en)
dataset::var_concept(beethoven$description_en)
dataset::var_concept(beethoven$alias_en)
dataset::var_concept(beethoven$P31)
dataset::var_concept(beethoven$P106)

head(dataset::get_variable_concepts(beethoven), 20)

# Referential continuity -----------------------------------------

dataset::var_namespace(beethoven$rowid)
dataset::as_character(beethoven$rowid)

paste0(
  dataset::var_namespace(beethoven$rowid),
  dataset::as_character(beethoven$rowid)
)

# Provenance -----------------------------------------------------

dataset::provenance(beethoven)

# Variable dictionary --------------------------------------------

variable_dictionary <- tibble::tibble(
  variable = names(beethoven),
  label = unname(dataset::var_label(
    beethoven,
    unlist = TRUE, null_action = "na"
  )),
  concept = vapply(beethoven, function(x) {
    value <- dataset::var_concept(x)
    if (is.null(value)) NA_character_ else value
  }, character(1)),
  namespace = vapply(beethoven, function(x) {
    value <- dataset::var_namespace(x)
    if (is.null(value)) NA_character_ else value
  }, character(1))
)

print(variable_dictionary, n = 20)

# Conversion -----------------------------------------------------

beethoven_tbl <- dataset::as_tibble(beethoven)
beethoven_df <- as.data.frame(beethoven)

class(beethoven_tbl)
class(beethoven_df)

all(vapply(beethoven_tbl, is.character, logical(1)))

# Metadata export ------------------------------------------------

dataset::as_datacite(beethoven)
dataset::as_dublincore(beethoven)
