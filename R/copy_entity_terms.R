# Prepare selected descriptive metadata for entity copying.
copy_entity_terms <- function(entity, languages, mode) {
  fields <- c("labels", "descriptions")
  
  if (mode %in% c("label_description_alias", "label_description_all")) {
    fields <- c(fields, "aliases")
  }
  
  payload <- list()
  
  for (field in fields) {
    selected <- intersect(languages, names(entity[[field]]))
    
    if (length(selected)) {
      payload[[field]] <- entity[[field]][selected]
    }
  }
  
  payload
}