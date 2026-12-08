devtools::load_all()

preview <- wb_federate_property(
  source_id = "P31",
  target_url = "https://example.com/wikibase/api.php",
  target_namespace = "https://example.com/wikibase/entity/",
  equivalence_target_pid = "P8",
  target = "json"
)

cat(preview)

preview <- wb_federate_property(
  source_id = "P214",
  target_url = "https://example.com/wikibase/api.php",
  target_namespace = "https://example.com/wikibase/entity/",
  equivalence_target_pid = "P8",
  target = "json"
)

cat(preview)


preview <- wb_federate_property(
  source_id = "P625",
  target_url = "https://example.com/wikibase/api.php",
  target_namespace = "https://example.com/wikibase/entity/",
  equivalence_target_pid = "P8",
  target = "json"
)

cat(preview)


preview <- wb_federate_property(
  source_id = "P31",
  target_url = "https://example.com/wikibase/api.php",
  target_namespace = "https://example.com/wikibase/entity/",
  equivalence_target_pid = "P8",
  match_languages = c("en", "hu", "nl"),
  target = "json"
)

cat(preview)


preview <- wb_federate_property(
  source_id = "P84",
  target_id = "P8",
  source_session = hundb_session,
  target_session = nomo_session,
  source_namespace = "https://reprexbase.eu/hundb/entity/",
  target_namespace = "https://reprexbase.eu/nomo/entity/",
  equivalence_source_pid = "P84",
  equivalence_target_pid = "P8",
  match_languages = c("en", "nl"),
  target = "json"
)

cat(preview)
