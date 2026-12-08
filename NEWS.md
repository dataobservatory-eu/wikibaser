# wikibaser 0.0.3

## Entity and statement creation

* Added `wb_create_entity()` for creating items and properties
  with multilingual metadata.
* Added `wb_create_statement()` for creating string, external
  identifier, URL and Commons media statements.
* Added reviewable JSON previews for entity and statement creation.

## Entity translation

* Added `wb_translate_entity()` for updating labels, descriptions
  and aliases independently of semantic statements.
* Added JSON previews for linguistic metadata updates.

## Bounded federation

* Added `wb_federate_property()` for establishing reviewed property
  correspondences between independently governed Wikibase
  repositories using `owl:equivalentProperty`.
* Added strict validation of datatypes, mandatory labels and
  optional descriptions in selected languages.
* Added detection of existing equivalence statements to prevent
  duplicate statement creation.
* Introduced simulated item (RID) and property (SID) identifiers
  for JSON previews without modifying live repositories.

## Local entity retrieval

* `wb_get_entity()` and `wb_entity_description()` now support
  direct retrieval from local entity JSON files, independently
  of authentication, API requests and cache management.
* Local retrieval preserves the original JSON response.

## Error handling and testing

* Improved structured Wikibase API error reporting, including
  identification of conflicting property labels.
* Extended deterministic offline tests for entity creation,
  translation, statement creation and property federation.

## Documentation

* Added a property federation vignette accompanying the
  Bounded Federation working paper.
* Extended the pkgdown reference and article index.

# wikibaser 0.0.2

## Entity retrieval and caching

* Added `wb_get_entity()` to retrieve Wikibase items and properties
  through the `wbgetentities` MediaWiki Action API module.
* Added `wb_entity_cache()` for persistent, repository-specific
  caching of original JSON responses.
* Added configurable cache freshness, retrieval policies,
  offline retrieval, cache fallback and validation.

## Entity descriptions and assertions

* Added `wb_entity_description()` to extract multilingual labels,
  descriptions and aliases into long or wide tables, with optional
  language filtering.
* Added `wb_entity_assertions()` to extract main statement values
  into property columns, with collapsed or widened multiple values.
* Added optional equivalent entity identifiers to support
  cross-repository mapping.
* Added `count_statements()` and `statement_density()` to analyse
  the distribution of statement values across entities and properties.

## Documentation and testing

* Added the vignette "Reproducible retrieval of Wikibase entities".
* Established the pkgdown website, package logo and favicon assets.
* Updated the README and GitHub Actions package-check workflow.

# wikibaser 0.0.1

## Initial development release

* Added authentication to MediaWiki and Wikibase instances with
  `wb_login()`.
* Added file uploads through the MediaWiki Action API with
  `wb_upload_file()`.
* Added internal helpers for session and upload file validation.
* Established the initial package structure and development workflow.