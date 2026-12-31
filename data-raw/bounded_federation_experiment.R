# RT13 — Datatype-sensitive bounded federation
# Companion to vignettes/bounded-federation.Rmd, draft 0.1.
#
# Run from Eviota/roundtrips root:
#   Rscript experiments/betwixt-ntriples/RT13-datatype-sensitive-selection/experiment.R
# Or source this file from an R session. No API calls or source writes.
# Optional: RT13_MANIFEST points to the archived RT07 input-manifest.csv.
# Optional: RT13_OUTPUT points to an existing/new experiment directory.
# Base R for controlled probes; digest needed only for a native archive.
#
# This is a deliberately bounded experimental harness, NOT a package
# implementation, RDF parser, ontology alignment or admission mechanism.

experiment_id <- "RT13-datatype-sensitive-selection"
series_dir <- file.path("experiments", "betwixt-ntriples")
experiment_dir <- Sys.getenv("RT13_OUTPUT", file.path(series_dir, experiment_id))
manifest_path <- Sys.getenv("RT13_MANIFEST", file.path(
  series_dir, "RT07-wikibase-relational", "evidence",
  "20261231T134302Z-input-manifest.csv"
))
timestamp <- format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")
out <- file.path(experiment_dir, "evidence", timestamp)
if (dir.exists(out)) stop("Run directory already exists: ", out)
dir.create(out, recursive = TRUE)
stopifnot(dir.exists(out))

write_table <- function(x, name) {
  write.csv(x, file.path(out, paste0(name, ".csv")), row.names = FALSE,
            fileEncoding = "UTF-8", na = "")
}
write_text <- function(x, name) {
  writeLines(enc2utf8(x), file.path(out, name), useBytes = TRUE)
}

# 1. Controlled source RDF ------------------------------------------------
# Fictional, Wikibase-shaped IRIs rather than claims about real Wikidata.
# The same simple value can have distinct statement identities and units.
# Exact lexical tokens are preserved; never decode an escaped NUL in R.

iri <- function(x) paste0("<", x, ">")
ns <- "https://example.invalid/wikibase/"
wd <- function(x) iri(paste0(ns, "entity/", x))
prop <- function(role, x) iri(paste0(ns, "prop/", role, x))
wb <- function(x) iri(paste0("http://wikiba.se/ontology#", x))
xsd <- function(x) iri(paste0("http://www.w3.org/2001/XMLSchema#", x))
st <- function(x) wd(paste0("statement/Q1-", x))
val <- function(x) iri(paste0(ns, "value/", x))
ref <- function(x) iri(paste0(ns, "reference/", x))
rdf_type <- iri("http://www.w3.org/1999/02/22-rdf-syntax-ns#type")
label <- iri("http://www.w3.org/2000/01/rdf-schema#label")
derived <- iri("http://www.w3.org/ns/prov#wasDerivedFrom")
lex <- function(x) iri(paste0("http://www.w3.org/ns/lemon/ontolex#", x))
typed <- function(value, datatype) paste0('"', value, '"^^', xsd(datatype))
tagged <- function(value, tag) paste0('"', value, '"@', tag)
# Only for fixture/log text without embedded control characters.
lit <- function(x) encodeString(as.character(x), quote = '"')

tr <- function(s, p, o) data.frame(
  subject = s, predicate = p, object = o, stringsAsFactors = FALSE
)
nt <- function(x) paste(x$subject, x$predicate, x$object, ".")
nq <- function(x, graph) {
  if (!nrow(x)) return(character())
  paste(x$subject, x$predicate, x$object, graph, ".")
}

statement <- function(name, pid, object, rank = "NormalRank", value = NULL,
                      root = wd("Q1")) {
  x <- rbind(tr(root, prop("", pid), st(name)),
             tr(st(name), rdf_type, wb("Statement")),
             tr(st(name), wb("rank"), wb(rank)),
             tr(st(name), prop("statement/", pid), object))
  if (!is.null(value)) {
    x <- rbind(x, tr(st(name), prop("statement/value/", pid), value))
  }
  x
}
quantity <- function(node, unit, amount = "2500") {
  rbind(tr(node, rdf_type, wb("QuantityValue")),
        tr(node, wb("quantityAmount"), typed(amount, "decimal")),
        tr(node, wb("quantityUnit"), unit),
        tr(node, wb("quantityLowerBound"), typed("2499", "decimal")),
        tr(node, wb("quantityUpperBound"), typed("2501", "decimal")))
}

fixture <- unique(rbind(
  tr(wd("Q1"), rdf_type, wb("Item")),
  tr(wd("Q1"), label, tagged("Example", "en")),
  tr(wd("Q1"), label, tagged("Pelda", "hu")),
  tr(wd("Q1"), label, tagged("Exemple", "fr")),
  statement("normal", "P1", wd("Q10")),
  statement("preferred", "P1", wd("Q11"), "PreferredRank"),
  statement("deprecated", "P1", wd("Q12"), "DeprecatedRank"),
  tr(st("preferred"), rdf_type, wb("BestRank")),
  tr(wd("Q1"), prop("direct/", "P1"), wd("Q11")),
  statement("title-en", "P2", tagged("Title", "en-GB")),
  statement("title-fr", "P2", tagged("Titre", "fr")),
  statement("qualified", "P2", tagged("Title", "en")),
  tr(st("qualified"), prop("qualifier/", "P3"), tagged("Note", "fr")),
  tr(st("qualified"), derived, ref("shared")),
  tr(st("normal"), derived, ref("shared")),
  tr(ref("shared"), rdf_type,
     iri("http://www.w3.org/ns/prov#Entity")),
  tr(ref("shared"), prop("reference/", "P4"), tagged("Source", "en")),
  statement("foreign-reference", "P2", tagged("Title", "en")),
  tr(st("foreign-reference"), derived, ref("foreign")),
  tr(ref("foreign"), prop("reference/", "P4"), tagged("Source", "fr")),
  statement("grams", "P5", typed("2500", "decimal"), value = val("g")),
  quantity(val("g"), wd("Q20")),
  statement("pounds", "P5", typed("2500", "decimal"), value = val("lb")),
  quantity(val("lb"), wd("Q21")),
  statement("quantity-qualified", "P2", tagged("Title", "en")),
  tr(st("quantity-qualified"), prop("qualifier/", "P5"),
     typed("2500", "decimal")),
  tr(st("quantity-qualified"), prop("qualifier/value/", "P5"), val("lb")),
  statement("unitless", "P5", typed("2500", "decimal"), value = val("one")),
  quantity(val("one"), iri("http://www.wikidata.org/entity/Q199")),
  statement("missing-unit", "P5", typed("2500", "decimal"),
            value = val("missing-unit")),
  tr(val("missing-unit"), rdf_type, wb("QuantityValue")),
  tr(val("missing-unit"), wb("quantityAmount"), typed("2500", "decimal")),
  statement("integer", "P6", typed("02500", "integer")),
  statement("decimal", "P6", typed("2500", "decimal")),
  statement("escaped", "P7", paste0('"a', "\\", 'u0000b"')),
  statement("time", "P8", typed("1870-01-01T00:00:00Z", "dateTime"),
            value = val("time")),
  tr(val("time"), rdf_type, wb("TimeValue")),
  tr(val("time"), wb("timeValue"),
     typed("1870-01-01T00:00:00Z", "dateTime")),
  tr(val("time"), wb("timePrecision"), typed("8", "integer")),
  tr(val("time"), wb("timeCalendarModel"), wd("Q30")),
  tr(val("time"), wb("timeTimezone"), typed("0", "integer")),
  tr(st("grams"), prop("statement/value-normalized/", "P5"), val("kg")),
  quantity(val("kg"), wd("Q22"), "2.5"),
  statement("unavailable-value", "P5", typed("8", "decimal"),
            value = val("absent")),
  tr(wd("L1"), rdf_type, lex("LexicalEntry")),
  tr(wd("L1"), iri("http://purl.org/dc/terms/language"), wd("Q40")),
  tr(wd("L1"), wb("lexicalCategory"), wd("Q50")),
  tr(wd("L1"), wb("lemma"), tagged("word", "en")),
  tr(wd("L1"), lex("lexicalForm"), wd("L1-F1")),
  tr(wd("L1-F1"), lex("representation"), tagged("word", "en")),
  tr(wd("L1"), lex("sense"), wd("L1-S1")),
  tr(wd("L1-S1"), iri("http://www.w3.org/2004/02/skos/core#definition"),
     tagged("definition", "en"))
))
write_text(nt(fixture), "controlled-source.nt")

# 2. Narrow selection probe ------------------------------------------------
# Only these fictional namespace conventions are interpreted by the probe.
# Unknown native encodings must be inventoried separately, not silently
# processed as though this were a complete Wikibase RDF implementation.

language_match <- function(tag, ranges) {
  if (is.null(ranges) || is.na(tag)) return(TRUE)
  tag <- tolower(tag)
  any(vapply(tolower(ranges), function(r) {
    r == "*" || tag == r || startsWith(tag, paste0(r, "-"))
  }, logical(1)))
}
language_tag <- function(token) {
  # Fixture tokens only: lexical strings are not decoded.
  pattern <- '^".*"@([A-Za-z0-9-]+)$'
  ifelse(grepl(pattern, token), sub(pattern, "\\1", token), NA_character_)
}
normalised <- function(x) grepl("/value-normalized/|/direct-normalized/",
                                x$predicate)
support_terms <- function(x) {
  unique(x[startsWith(x, paste0("<", ns, "value/")) |
             startsWith(x, paste0("<", ns, "reference/"))])
}
closure <- function(source, seed) {
  repeat {
    nodes <- support_terms(seed$object)
    expanded <- unique(rbind(seed, source[source$subject %in% nodes, ]))
    if (nrow(expanded) == nrow(seed)) return(expanded)
    seed <- expanded
  }
}

select_probe <- function(source, languages = NULL, units = NULL,
                         unresolved = c("exclude", "retain", "error")) {
  unresolved <- match.arg(unresolved)
  working <- source[!normalised(source), ]
  links <- working[grepl(paste0("^<", ns, "prop/P[0-9]+>$"),
                         working$predicate), ]
  selected <- working[FALSE, ]
  events <- data.frame(statement = character(), component = character(),
                       observed = character(), code = character(),
                       severity = character(), action = character())
  add <- function(statement, component, observed, code, severity, action) {
    events <<- rbind(events, data.frame(
      statement, component, observed, code, severity, action
    ))
  }
  for (i in seq_len(nrow(links))) {
    link <- links[i, ]
    sid <- link$object
    body <- working[working$subject == sid, ]
    rank <- body$object[body$predicate == wb("rank")]
    if (identical(rank, wb("DeprecatedRank"))) {
      add(sid, wb("rank"), rank, "rank_outside_scope", "info", "exclude")
      next
    }
    pid <- sub("^.*/(P[0-9]+)>$", "\\1", link$predicate)
    main <- body[body$predicate == prop("statement/", pid), ]
    complete <- closure(working, rbind(link, body))
    context <- complete[
      grepl("/prop/(qualifier|reference)/", complete$predicate), ]
    main_tags <- language_tag(main$object)
    context_tags <- language_tag(context$object)
    outside_main <- !vapply(main_tags, language_match, logical(1),
                            ranges = languages)
    outside_context <- !vapply(context_tags, language_match, logical(1),
                               ranges = languages)
    if (any(outside_main)) {
      add(sid, main$predicate[which(outside_main)[1]],
          main$object[which(outside_main)[1]],
          "main_language_outside_scope", "info", "exclude")
      next
    }
    if (any(outside_context)) {
      for (j in which(outside_context)) {
        add(sid, context$predicate[j], context$object[j],
            "context_outside_scope", "warning", "exclude")
      }
      next
    }
    # Native value and reference links must have supporting descriptions.
    requested <- support_terms(complete$object)
    missing <- setdiff(requested, complete$subject)
    issue <- if (length(missing)) "missing_value_support" else NULL
    observed <- if (length(missing)) missing[1] else ""
    component <- if (length(missing)) {
      complete$predicate[match(missing[1], complete$object)]
    } else ""
    quantities <- complete$subject[
      complete$predicate == rdf_type & complete$object == wb("QuantityValue")]
    outside_unit <- FALSE
    for (q in unique(quantities)) {
      unit <- complete$object[complete$subject == q &
                                complete$predicate == wb("quantityUnit")]
      if (length(unit) != 1L) {
        issue <- "mapping_unresolved"
        observed <- q
        component <- wb("quantityUnit")
      } else if (!is.null(units) &&
                 !unit %in% c(units, iri("http://www.wikidata.org/entity/Q199"))) {
        # Determine whether the quantity is a main value or context.
        is_main <- any(body$object == q &
                         body$predicate == prop("statement/value/", pid))
        add(sid, wb("quantityUnit"), unit,
            if (is_main) "main_unit_outside_scope" else "context_outside_scope",
            if (is_main) "info" else "warning", "exclude")
        outside_unit <- TRUE
      }
    }
    if (outside_unit) next
    if (!is.null(issue)) {
      add(sid, component, observed, issue,
          if (unresolved == "error") "error" else "warning", unresolved)
      if (unresolved != "retain") next
    }
    selected <- unique(rbind(selected, complete))
  }
  # Root and lexical core for the fixture only; no external graph traversal.
  roots <- wd(c("Q1", "L1", "L1-F1", "L1-S1"))
  core <- working[working$subject %in% roots &
                    !grepl("/prop/", working$predicate), ]
  metadata <- core$predicate == label |
    core$predicate == iri("http://www.w3.org/2004/02/skos/core#definition")
  eligible <- vapply(language_tag(core$object), language_match, logical(1),
                     ranges = languages)
  selected <- unique(rbind(selected, core[!metadata | eligible, ]))
  selected <- selected[!(selected$predicate == rdf_type &
                           selected$object == wb("BestRank")), ]
  list(graph = selected, events = events,
       failed = any(events$severity == "error"))
}

# 3. Durable diagnostic graph and warning projection -----------------------
# A scoped URN vocabulary is experimental; no new domain claims are made.
diag <- function(x) iri(paste0("urn:wikibaser:diagnostic:", x))
prov <- function(x) iri(paste0("http://www.w3.org/ns/prov#", x))
make_log <- function(result, case, languages, units, policy) {
  base <- paste0("urn:rt13:", timestamp, ":", case, ":")
  operation <- iri(paste0(base, "operation"))
  graph <- iri(paste0(base, "selected"))
  log_graph <- iri(paste0(base, "log"))
  # MD5 here identifies this local synthetic file, not archive authenticity.
  fingerprint <- unname(tools::md5sum(file.path(out, "controlled-source.nt")))
  log <- rbind(
    tr(operation, rdf_type, prov("Activity")),
    tr(operation, diag("sourceRepository"), iri(ns)),
    tr(operation, diag("sourceFingerprint"), lit(fingerprint)),
    tr(operation, diag("selectedGraph"), graph),
    tr(operation, diag("status"), lit(if (result$failed) "failed" else "complete")),
    tr(operation, diag("unresolvedPolicy"), lit(policy)),
    tr(operation, diag("languageScope"),
       lit(if (is.null(languages)) "unrestricted" else paste(languages, collapse = ","))),
    tr(operation, diag("unitScope"),
       lit(if (is.null(units)) "unrestricted" else paste(units, collapse = ","))),
    tr(operation, diag("selectedTripleCount"),
       typed(if (result$failed) "0" else nrow(result$graph), "integer")),
    tr(operation, diag("diagnosticCount"), typed(nrow(result$events), "integer"))
  )
  for (i in seq_len(nrow(result$events))) {
    e <- result$events[i, ]
    event <- iri(paste0(base, "event:", i))
    log <- rbind(
      log, tr(operation, diag("event"), event),
      tr(event, diag("statement"), e$statement),
      tr(event, diag("component"), e$component),
      # Store observed serialised term as a string, without decoding it.
      tr(event, diag("observedToken"), lit(e$observed)),
      tr(event, diag("code"), lit(e$code)),
      tr(event, diag("severity"), lit(e$severity)),
      tr(event, diag("action"), lit(e$action))
    )
  }
  list(triples = log, graph = graph, log_graph = log_graph)
}

# Query the log graph's relational triple representation, rather than
# generating warnings from separate, potentially divergent state.
warn_from_log <- function(log) {
  sev <- log[log$predicate == diag("severity"), ]
  affected <- sev$subject[sev$object %in% lit(c("warning", "error"))]
  codes <- log[log$subject %in% affected & log$predicate == diag("code"), ]
  actions <- log[log$subject %in% affected & log$predicate == diag("action"), ]
  statements <- log[log$subject %in% affected &
                      log$predicate == diag("statement"), ]
  if (!nrow(codes)) return(invisible(NULL))
  explanations <- setNames(
    c("a qualifier or reference is outside the declared scope",
      "a referenced native value or reference description is missing",
      "a native quantity has missing or ambiguous unit context"),
    lit(c("context_outside_scope", "missing_value_support",
          "mapping_unresolved"))
  )
  reason <- unname(explanations[codes$object])
  reason[is.na(reason)] <- codes$object[is.na(reason)]
  action <- actions$object[match(codes$subject, actions$subject)]
  groups <- table(paste(reason, "(action:", action, ")"))
  examples <- unique(statements$object)
  msg <- paste0(paste(as.integer(groups), "event(s):", names(groups),
                      collapse = "; "),
                ". Affected source statements include ",
                paste(head(examples, 3), collapse = ", "),
                '. See vignette("bounded-federation", package = "wikibaser").')
  if (any(sev$object == lit("error"))) stop(msg, call. = FALSE)
  warning(msg, call. = FALSE)
}

run_case <- function(case, languages = NULL, units = NULL, policy = "exclude",
                     source = fixture) {
  result <- select_probe(source, languages, units, policy)
  log <- make_log(result, case, languages, units, policy)
  # A failed operation exposes its log, not a purported successful graph.
  selected <- if (result$failed) character() else nq(result$graph, log$graph)
  write_text(c(selected, nq(log$triples, log$log_graph)),
             paste0(case, ".nq"))
  write_table(result$events, paste0(case, "-diagnostics"))
  conditions <- character()
  stopped <- FALSE
  tryCatch(
    withCallingHandlers(warn_from_log(log$triples), warning = function(w) {
      conditions <<- c(conditions, conditionMessage(w))
      message("Captured warning: ", conditionMessage(w))
      invokeRestart("muffleWarning")
    }),
    error = function(e) {
      conditions <<- c(conditions, conditionMessage(e))
      stopped <<- TRUE
      message("Captured expected stop: ", conditionMessage(e))
    }
  )
  write_text(conditions, paste0(case, "-conditions.txt"))
  result$conditions <- conditions
  result$stopped <- stopped
  result$log <- log$triples
  result
}

# 4. Controlled experiment and explicit result ledger ---------------------
unrestricted <- run_case("unrestricted")
restricted <- run_case("restricted", "en", wd("Q20"))
retained <- run_case("retain-unresolved", "en", wd("Q20"), "retain")
failed <- run_case("error-unresolved", "en", wd("Q20"), "error")
reordered <- select_probe(fixture[rev(seq_len(nrow(fixture))), ],
                          "en", wd("Q20"))

has_stmt <- function(r, name) st(name) %in% r$graph$subject
has <- function(r, s, p, o) any(r$graph$subject == s &
                                  r$graph$predicate == p & r$graph$object == o)
results <- data.frame(check = character(), status = character(),
                      observation = character())
record <- function(check, passed, observation) {
  status <- if (is.na(passed)) "not evaluated" else
    if (passed) "corroborated" else "not corroborated"
  results <<- rbind(results, data.frame(check, status, observation))
}
record("E1-rank", has_stmt(restricted, "normal") &&
         has_stmt(restricted, "preferred") &&
         !has_stmt(restricted, "deprecated") &&
         !any(restricted$graph$object == wb("BestRank")) &&
         !any(grepl("/prop/direct/", restricted$graph$predicate)),
       "Original normal/preferred identity; no deprecated, BestRank or direct.")
record("E2-lexical", all(c(typed("02500", "integer"), typed("2500", "decimal"),
                         paste0('"a', "\\", 'u0000b"')) %in%
                         restricted$graph$object),
       "Serialized lexical tokens survive; decoded NUL behaviour not tested.")
record("E3-language", has_stmt(restricted, "title-en") &&
         !has_stmt(restricted, "title-fr") && has_stmt(unrestricted, "title-fr") &&
         !tagged("Exemple", "fr") %in% restricted$graph$object,
       "Basic language range en matches en-GB; French title/label excluded.")
record("E4-quantity", has_stmt(restricted, "grams") &&
         has_stmt(restricted, "unitless") &&
         !has_stmt(restricted, "pounds") &&
         has(restricted, val("g"), wb("quantityUnit"), wd("Q20")) &&
         has(restricted, val("g"), wb("quantityUpperBound"),
             typed("2501", "decimal")) &&
         !val("kg") %in% restricted$graph$subject,
       "Native unit, bounds and unitless distinction survive; no normalisation.")
record("E4-time", has(restricted, val("time"), wb("timePrecision"),
                     typed("8", "integer")) &&
         has(restricted, val("time"), wb("timeCalendarModel"), wd("Q30")),
       "Native precision and calendar survive.")
record("E5-context", !has_stmt(restricted, "qualified") &&
         !has_stmt(restricted, "foreign-reference") &&
         !has_stmt(restricted, "quantity-qualified") &&
         has_stmt(restricted, "normal") &&
         has(restricted, st("normal"), derived, ref("shared")) &&
         ref("shared") %in% restricted$graph$subject &&
         sum(restricted$events$code == "context_outside_scope") == 3,
       "Whole affected statements excluded; shared reference retained.")
record("E6-lexical-core", all(wd(c("L1", "L1-F1", "L1-S1")) %in%
                                restricted$graph$subject),
       "Fixture lexical identity and constituent structures retained.")
record("E7-policy", !has_stmt(restricted, "missing-unit") &&
         has_stmt(retained, "missing-unit") &&
         has_stmt(retained, "unavailable-value") &&
         length(restricted$conditions) > 0 &&
         length(retained$conditions) > 0 &&
         failed$failed && failed$stopped &&
         file.exists(file.path(out, "error-unresolved.nq")),
       "Exclude/retain warnings and a captured stop after log persistence.")
record("E8-order", setequal(nt(reordered$graph), nt(restricted$graph)),
       "Shuffled input yields same selected triple set, not same line order.")
record("E8-subset", all(nt(restricted$graph) %in% nt(fixture)),
       "Every selected domain triple is present in the original fixture.")
# Relational projection baseline: serialized terms are preserved in CSV.
write_table(restricted$graph, "selected-triples")
roundtrip <- read.csv(file.path(out, "selected-triples.csv"),
                      colClasses = "character", check.names = FALSE)
record("E8-relational", setequal(nt(roundtrip), nt(restricted$graph)),
       "CSV long-form reconstruction of selected serialized terms only.")

for (x in c("E1-explicit-direct", "E2-parser-NUL", "E3-concept-code-mapping",
            "E3-sitelink-language", "E4-quantity-code-mapping",
            "E4-spatial-and-snak-types", "E5-explicit-context-omission",
            "E6-translation-targets", "E6-property-declarations",
            "E7-production-log-vocabulary", "E8-independent-RDF-parser",
            "E8-blank-node-isomorphism", "E8-Betwixt-review")) {
  record(x, NA, "Requires dedicated native fixtures or another implementation.")
}

# 5. Optional real corpus inventory ---------------------------------------
# RT07 native files, not RT09 already-reduced RDF. This is intentionally a
# lexical inventory only. It cannot certify validity or representation closure.
# It never mixes blank nodes across source documents.
if (file.exists(manifest_path)) {
  if (!requireNamespace("digest", quietly = TRUE)) {
    record("E9-real-corpus", NA, "Install digest to verify RT07 input hashes.")
  } else {
    manifest <- read.csv(manifest_path, colClasses = "character")
    stopifnot(all(c("id", "format", "path", "sha256") %in% names(manifest)))
    inputs <- manifest[manifest$format == "nt", ]
    stopifnot(nrow(inputs) > 0L, all(file.exists(inputs$path)))
    hash <- function(path) digest::digest(file = path, algo = "sha256")
    observed <- vapply(inputs$path, hash, character(1))
    stopifnot(all(tolower(observed) == tolower(inputs$sha256)))
    inventory <- do.call(rbind, lapply(seq_len(nrow(inputs)), function(i) {
      lines <- readLines(inputs$path[i], encoding = "UTF-8", warn = TRUE)
      lines <- unique(lines[!grepl("^\\s*(#|$)", lines)])
      # Coordinates follow the narrow native serialisation assumption of RT09.
      # Do not silently drop unrecognised lines.
      pattern <- "^(\\S+)\\s+(<[^>]+>)\\s+(.*)\\s+\\.$"
      valid <- grepl(pattern, lines, perl = TRUE)
      predicates <- sub(pattern, "\\2", lines[valid], perl = TRUE)
      objects <- sub(pattern, "\\3", lines[valid], perl = TRUE)
      rows <- data.frame(
        id = inputs$id[i], triples = length(lines), unclassified = sum(!valid),
        normal = sum(predicates == wb("rank") & objects == wb("NormalRank")),
        preferred = sum(predicates == wb("rank") &
                          objects == wb("PreferredRank")),
        deprecated = sum(predicates == wb("rank") &
                           objects == wb("DeprecatedRank")),
        best_rank = sum(objects == wb("BestRank")),
        direct = sum(grepl("/prop/direct/", predicates)),
        normalised = sum(grepl("/value-normalized/|/direct-normalized/",
                               predicates)),
        unit = sum(predicates == wb("quantityUnit")),
        time_precision = sum(predicates == wb("timePrecision")),
        language_tagged = sum(!is.na(language_tag(objects))),
        ontolex = sum(grepl("ontolex#", predicates)),
        sitelinks = sum(grepl("schema.org/about>", predicates)),
        property_declarations = sum(predicates == wb("propertyType"))
      )
      if (any(!valid)) write_text(lines[!valid],
                                  paste0(inputs$id[i], "-unclassified.txt"))
      rows
    }))
    after <- vapply(inputs$path, hash, character(1))
    write_table(inputs, "native-input-manifest")
    write_table(inventory, "native-inventory")
    record("E9-input-integrity", all(observed == after),
           "Archived N-Triples hashes verified before and after read.")
    record("E9-real-corpus", all(inventory$unclassified == 0L),
           "Lexical coordinate inventory only; not semantic validation.")
    record("E9-production-selection", NA,
           "Fictional namespace probe deliberately not applied to native RDF.")
  }
} else {
  record("E9-real-corpus", NA,
         paste("Archived RT07 manifest not found:", manifest_path))
}

# 6. Preserve failures and outstanding issues -----------------------------
write_table(results, "results")
write_text(capture.output(sessionInfo()), "session-info.txt")
write_text(c(
  "# RT13 — Datatype-sensitive bounded federation",
  "", paste("Run:", timestamp),
  "", "Controlled fixture probes; no admission and no source mutation.",
  "A corroborated probe does not establish a general RDF or federation theorem.",
  "", paste("Corroborated:", sum(results$status == "corroborated")),
  paste("Not corroborated:", sum(results$status == "not corroborated")),
  paste("Not evaluated:", sum(results$status == "not evaluated")),
  "", "## Results", "", capture.output(print(results, row.names = FALSE)),
  "", "Revise bounded-federation.Rmd where observed results require it.",
  "Native parser checks, mappings and full production selection are pending."
), "experiment.md")

print(results, row.names = FALSE)
message("Evidence saved in ", out)
if (any(results$status == "not corroborated")) {
  stop("One or more experimental checks failed; see results.csv.", call. = FALSE)
}
