# Document and load the development package
rm(list = c(
  "wb_copy_entity", "wb_create_entity",
  "wb_federate_item", "wb_translate_entity"
), envir = .GlobalEnv)

devtools::load_all()
devtools::document()

# Authenticate with the Finno-Ugric Wikibase
fu_session <- wb_login(
  url = "https://reprexbase.eu/fu/api.php",
  username = "Antaldaniel",
  password = keyring::key_get(
    service = "fu",
    username = "Antaldaniel",
    keyring = "reprexbase"
  )
)

# Enumerate all supported entity types
entities <- wb_list_entities(session = fu_session)

table(entities$entity_type)
head(entities)
tail(entities)

# Enumerate items
items <- wb_list_entities(
  type = "item", session = fu_session
)

# Enumerate properties
properties <- wb_list_entities(
  type = "property", session = fu_session
)

# Enumerate lexemes
lexemes <- wb_list_entities(
  type = "lexeme", session = fu_session
)

# Enumerate items within an inclusive numeric range
items_range <- wb_list_entities(
  type = "item", session = fu_session,
  from = 10, to = 100
)

# Enumerate multiple entity types
items_properties <- wb_list_entities(
  type = c("item", "property"),
  session = fu_session
)

# Verify the results
stopifnot(
  all(grepl("^Q[1-9][0-9]*$", items$id)),
  all(grepl("^P[1-9][0-9]*$", properties$id)),
  all(items_range$id %in% paste0("Q", 10:100)),
  all(items_range$id %in% items$id),
  !anyDuplicated(entities$id),
  setequal(items_properties$id, c(items$id, properties$id))
)

# Inspect the results
print(items_range)
print(properties)


item_numbers <- as.numeric(sub("^Q", "", items$id))

stopifnot(
  all(grepl("^L[1-9][0-9]*$", lexemes$id)),
  setequal(entities$id, c(items$id, properties$id, lexemes$id)),
  identical(
    items_range$id,
    items$id[item_numbers >= 10 & item_numbers <= 100]
  ),
  !is.unsorted(item_numbers),
  !anyDuplicated(entities$page_id)
)


saveRDS(entities, "data-raw/fu_entity_inventory.rds")
