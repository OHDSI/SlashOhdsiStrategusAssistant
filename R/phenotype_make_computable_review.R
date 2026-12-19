.studyAgentSlashPmcMark <- function(x) identical(tolower(trimws(as.character(x %||% "")[1])), "x")

.studyAgentSlashPmcStatePath <- function(artifact_dir) file.path(artifact_dir, "review-state.json")

.studyAgentSlashPmcHasPendingReview <- function(output_dir, role_label) {
  artifact_dir <- file.path(output_dir, "phenotype-make-computable", tolower(role_label))
  state_path <- .studyAgentSlashPmcStatePath(artifact_dir)
  if (!file.exists(state_path)) return(FALSE)
  state <- tryCatch(jsonlite::read_json(state_path, simplifyVector = FALSE), error = function(e) NULL)
  is.list(state) && identical(as.character(state$status %||% ""), "awaiting_review")
}

.studyAgentSlashPmcReviewActionPrompt <- function(zero, atlas_action, expansion = "") {
  if (isTRUE(zero)) {
    return(paste0(
      "Next step\n  Options:\n",
      if (isTRUE(atlas_action)) "    `atlas`    Review in Atlas vocabulary search (*recommended*)\n" else "",
      "    `json`     Use Atlas/ACP concept-set JSON\n",
      "    `revise`   Change the clinical search term and rerun scope review\n",
      "    `source`   Choose another cohort source\n",
      "    `/ohdsi`   Ask a question about this step\n",
      "    `/back`    Return to the prior step"
    ))
  } else {
    paste0(
      "Concept review action\n  Options:\n",
      if (isTRUE(atlas_action)) "    `atlas`    Review in Atlas (*recommended*)\n" else "",
      "    `csv`      Download and validate the CSV review\n",
      "    `later`    Save this review and resume later\n",
      if (nzchar(expansion)) paste0("    `", sub("=.*$", "", expansion), "`      ", sub("^[^=]+=", "", expansion), "\n") else "",
      "    `json`     Use Atlas/ACP concept-set JSON\n",
      "    `source`   Choose another cohort source\n",
      "    `/ohdsi`   Ask a question about this step\n",
      "    `/back`    Return to the prior step"
    )
  }
}

.studyAgentSlashPmcSaveState <- function(artifact_dir, role_label, narrative, scope, review, status, write_json, reviewed_requirements = list()) {
  write_json(list(schema_version = 1L, status = status, role_label = role_label,
    narrative_statement = narrative, scope = scope, review = review,
    reviewed_requirements = reviewed_requirements,
    artifacts = list(candidate_csv = "concept-review.csv", manifest = "concept-review-manifest.json",
      requirements = "scope-authoring-requirements.json", approval = "concept-set-approval.json",
      emission = "emission-response.json")),
    .studyAgentSlashPmcStatePath(artifact_dir))
}

.studyAgentSlashPmcReviewCsv <- function(csv_path, manifest_path, review_id) {
  if (!file.exists(csv_path)) stop(sprintf("Reviewed CSV was not found: %s", csv_path))
  if (!file.exists(manifest_path)) stop(sprintf("Review manifest was not found: %s", manifest_path))
  manifest <- jsonlite::read_json(manifest_path, simplifyVector = FALSE)
  if (!identical(as.character(manifest$review_id %||% ""), as.character(review_id %||% ""))) stop("The review manifest is not for this ACP review session.")
  rows <- utils::read.csv(csv_path, check.names = FALSE, stringsAsFactors = FALSE, colClasses = "character", na.strings = c("", "NA"))
  needed <- c("concept_set_name", "concept_id", "concept_name", "domain", "standard_concept", "standard_concept_status",
    "assessment_status", "precision_eligible", "relationship_evidence", "review_include_concept",
    "review_include_descendants", "review_include_mapped", "review_exclude_concepts",
    "review_exclude_descendants", "review_exclude_mapped")
  missing <- setdiff(needed, names(rows)); if (length(missing)) stop(sprintf("Reviewed CSV is missing columns: %s", paste(missing, collapse = ", ")))
  groups <- list(); preview <- list()
  if (nrow(rows)) for (i in seq_len(nrow(rows))) {
    row <- rows[i, , drop = FALSE]
    inc <- .studyAgentSlashPmcMark(row$review_include_concept); exc <- .studyAgentSlashPmcMark(row$review_exclude_concepts)
    inc_d <- .studyAgentSlashPmcMark(row$review_include_descendants); inc_m <- .studyAgentSlashPmcMark(row$review_include_mapped)
    exc_d <- .studyAgentSlashPmcMark(row$review_exclude_descendants); exc_m <- .studyAgentSlashPmcMark(row$review_exclude_mapped)
    if (inc && exc) stop(sprintf("CSV row %s marks both include and exclude.", i))
    if ((inc_d || inc_m) && !inc) stop(sprintf("CSV row %s has inclusion policy marks without review_include_concept.", i))
    if ((exc_d || exc_m) && !exc) stop(sprintf("CSV row %s has exclusion policy marks without review_exclude_concepts.", i))
    if (!inc && !exc) next
    if (identical(as.character(manifest$source %||% ""), "phenotype_code_mapping_evidence")) {
      eligible_keys <- as.character(unlist(manifest$eligible_candidate_keys %||% character(0), use.names = FALSE))
      candidate_key <- paste(as.character(row$concept_id), trimws(as.character(row$domain)), sep = "|")
      if ((inc || exc) && !candidate_key %in% eligible_keys) stop(sprintf("CSV row %s is not eligible for the confirmed-domain mapping review.", i))
    }
    id <- suppressWarnings(as.integer(row$concept_id)); name <- trimws(as.character(row$concept_set_name)); domain <- trimws(as.character(row$domain))
    if (is.na(id) || id <= 0L || !nzchar(name) || !nzchar(domain)) stop(sprintf("CSV row %s has invalid frozen concept-set name, domain, or id.", i))
    key <- paste(name, domain, sep = "\r")
    if (is.null(groups[[key]])) groups[[key]] <- list(name = name, domain = domain, items = list())
    item <- list(concept_id = id, domain = domain, include_descendants = if (inc) inc_d else exc_d,
      include_mapped = if (inc) inc_m else exc_m, is_excluded = exc)
    groups[[key]]$items[[length(groups[[key]]$items) + 1L]] <- item
    preview[[length(preview) + 1L]] <- list(concept_set_name = name, concept_id = id, concept_name = as.character(row$concept_name),
      domain = domain, standard_concept = as.character(row$standard_concept), standard_concept_status = as.character(row$standard_concept_status),
      policy = if (exc) "Exclude" else paste0("Include", if (inc_d) " + descendants" else "", if (inc_m) " + mapped" else ""),
      assessment_status = as.character(row$assessment_status), precision_eligible = as.character(row$precision_eligible), relationship_evidence = as.character(row$relationship_evidence))
  }
  sets <- unname(lapply(groups, identity)); if (!length(sets)) stop("No concepts were selected in the reviewed CSV.")
  list(concept_sets = sets, approval_preview = preview)
}


.studyAgentSlashPmcWriteAtlasMappingExports <- function(rows, source_title, artifact_dir, write_json) {
  eligible <- rows[rows$precision_eligible == "TRUE", , drop = FALSE]
  if (!nrow(eligible)) return(character(0))
  paths <- character(0)
  for (domain in unique(eligible$domain)) {
    domain_rows <- eligible[eligible$domain == domain, , drop = FALSE]
    items <- lapply(seq_len(nrow(domain_rows)), function(i) {
      row <- domain_rows[i, , drop = FALSE]
      list(
        concept = list(
          CONCEPT_CLASS_ID = as.character(row$concept_class_id %||% ""),
          CONCEPT_CODE = as.character(row$concept_code %||% ""),
          CONCEPT_ID = suppressWarnings(as.integer(row$concept_id)),
          CONCEPT_NAME = as.character(row$concept_name),
          DOMAIN_ID = as.character(row$domain),
          INVALID_REASON = if (nzchar(as.character(row$invalid_reason %||% ""))) as.character(row$invalid_reason) else NA_character_,
          INVALID_REASON_CAPTION = as.character(row$invalid_reason_caption %||% "Valid"),
          STANDARD_CONCEPT = as.character(row$standard_concept %||% "S"),
          STANDARD_CONCEPT_CAPTION = as.character(row$standard_concept_caption %||% "Standard"),
          VOCABULARY_ID = as.character(row$vocabulary_id %||% ""),
          VALID_START_DATE = as.character(row$valid_start_date %||% ""),
          VALID_END_DATE = as.character(row$valid_end_date %||% "")
        ),
        isExcluded = FALSE,
        includeDescendants = FALSE,
        includeMapped = FALSE
      )
    })
    safe_domain <- gsub("[^A-Za-z0-9_-]+", "_", tolower(domain))
    path <- file.path(artifact_dir, paste0("atlas-mapping-review-", safe_domain, ".json"))
    write_json(list(items = items), path)
    paths <- c(paths, path)
  }
  paths
}

.studyAgentSlashPmcWriteMappingEvidenceReview <- function(mapping_evidence, source_title, artifact_dir, write_json) {
  if (!identical(as.character(mapping_evidence$status %||% ""), "ok")) return(NULL)
  results <- mapping_evidence$code_results %||% list()
  rows <- unlist(lapply(results, function(result) {
    candidates <- result$standard_candidates %||% list()
    if (!identical(result$status %||% "", "mapped") && !identical(result$status %||% "", "ambiguous_mapping")) return(list())
    lapply(candidates, function(candidate) {
      atlas_concept <- candidate$atlas_concept %||% list()
      scalar <- function(value, default = "") {
        if (is.null(value) || !length(value) || is.list(value) || is.na(value[[1]])) return(default)
        as.character(value[[1]])
      }
      data.frame(
        concept_set_name = paste0("Mapped source evidence: ", source_title),
        concept_id = scalar(candidate$concept_id),
        concept_name = scalar(candidate$concept_name),
        domain = scalar(candidate$domain_id),
        concept_class_id = scalar(atlas_concept$CONCEPT_CLASS_ID),
        concept_code = scalar(atlas_concept$CONCEPT_CODE),
        invalid_reason = scalar(atlas_concept$INVALID_REASON),
        invalid_reason_caption = scalar(atlas_concept$INVALID_REASON_CAPTION, "Valid"),
        standard_concept_caption = scalar(atlas_concept$STANDARD_CONCEPT_CAPTION, "Standard"),
        valid_start_date = scalar(atlas_concept$VALID_START_DATE),
        valid_end_date = scalar(atlas_concept$VALID_END_DATE),
        vocabulary_id = scalar(candidate$vocabulary_id),
        standard_concept = "S", standard_concept_status = scalar(candidate$mapping_method, "mapped_source_evidence"),
        assessment_status = paste0("mapping_evidence:", scalar(candidate$domain_policy_status, "expected_domain_required")),
        precision_eligible = if (identical(scalar(candidate$domain_policy_status), "eligible_for_review")) "TRUE" else "FALSE",
        relationship_evidence = sprintf("%s from %s:%s", scalar(candidate$mapping_method, "Maps to"), scalar(result$source_vocabulary_id), scalar(result$source_code)),
        review_include_concept = "", review_include_descendants = "", review_include_mapped = "",
        review_exclude_concepts = "", review_exclude_descendants = "", review_exclude_mapped = "",
        stringsAsFactors = FALSE
      )
    })
  }), recursive = FALSE)
  if (!length(rows)) return(NULL)
  rows <- do.call(rbind, rows)
  rows <- rows[!is.na(rows$concept_id) & nzchar(rows$concept_id) & nzchar(rows$domain), , drop = FALSE]
  if (!nrow(rows)) return(NULL)
  rows <- rows[!duplicated(rows[, c("concept_id", "domain")]), , drop = FALSE]
  eligible_rows <- rows$precision_eligible == "TRUE"
  eligible_rows[is.na(eligible_rows)] <- FALSE
  eligible_keys <- unique(paste(rows$concept_id[eligible_rows], rows$domain[eligible_rows], sep = "|"))
  if (!length(eligible_keys)) return(NULL)
  review_id <- paste0("mapping-", as.integer(Sys.time()))
  csv <- file.path(artifact_dir, "mapping-concept-review.csv")
  manifest <- file.path(artifact_dir, "mapping-concept-review-manifest.json")
  utils::write.csv(rows, csv, row.names = FALSE, na = "")
  atlas_exports <- .studyAgentSlashPmcWriteAtlasMappingExports(rows, source_title, artifact_dir, write_json)
  write_json(list(
    schema_version = 1L,
    review_id = review_id,
    source = "phenotype_code_mapping_evidence",
    selection_guardrail = "Rows are unapproved mapping evidence. Only confirmed-domain eligible rows may be selected; edit only review_* columns and explicitly approve an exact policy before emission.",
    eligible_candidate_keys = eligible_keys,
    atlas_exports = atlas_exports,
    atlas_recommendation = if (nrow(rows) > 500L) "required" else if (nrow(rows) > 100L) "strongly_recommended" else "optional"
  ), manifest)
  list(review_id = review_id, csv = csv, manifest = manifest, candidate_count = nrow(rows), eligible_candidate_count = length(eligible_keys), atlas_exports = atlas_exports, atlas_recommendation = if (nrow(rows) > 500L) "required" else if (nrow(rows) > 100L) "strongly_recommended" else "optional")
}

.studyAgentSlashPmcScopeDomain <- function(scope) {
  domains <- unlist(scope$criterion_domains %||% list(), use.names = FALSE)
  domains <- unique(trimws(as.character(domains %||% character())))
  domains <- domains[nzchar(domains)]
  if (length(domains) == 1L) domains[[1]] else ""
}

.studyAgentSlashPmcExternalSets <- function(path, fallback_name, fallback_domain = "") {
  if (!file.exists(path)) stop(sprintf("Concept-set JSON was not found: %s", path))
  value <- jsonlite::read_json(path, simplifyVector = FALSE)
  direct <- value$concept_sets %||% NULL
  if (is.list(direct) && length(direct)) return(direct)
  if (is.list(value) && length(value) && is.list(value[[1]]) && !is.null(value[[1]]$items)) return(value)
  atlas <- value$items %||% value$expression$items %||% NULL
  if (!is.list(atlas) || !length(atlas)) stop("JSON must contain ACP concept_sets, a bare Atlas items array, or an Atlas expression.items array.")
  items <- lapply(atlas, function(x) {
    concept <- x$concept %||% list(); id <- suppressWarnings(as.integer(x$concept_id %||% x$conceptId %||% concept$CONCEPT_ID %||% concept$conceptId))
    domain <- as.character(x$domain %||% concept$DOMAIN_ID %||% concept$domainId %||% fallback_domain %||% "")
    if (is.na(id) || id <= 0L || !nzchar(domain)) stop("Every Atlas item needs a concept id and domain.")
    list(concept_id = id, domain = domain, include_descendants = isTRUE(x$includeDescendants %||% FALSE),
      include_mapped = isTRUE(x$includeMapped %||% FALSE), is_excluded = isTRUE(x$isExcluded %||% FALSE))
  })
  domains <- unique(vapply(items, `[[`, character(1), "domain")); if (length(domains) != 1L) stop("Mixed-domain Atlas exports require separate reviewed sets.")
  list(list(name = as.character(value$name %||% fallback_name), domain = domains[[1]], items = items))
}

.studyAgentSlashPmcPrintPreview <- function(preview) {
  cat("\nExact concept-set policy preview:\n")
  for (x in preview) cat(sprintf("- %s | %s | %s | %s | %s\n", x$concept_set_name, x$concept_id, x$concept_name, x$domain, x$policy))
}

.studyAgentSlashPmcLocalValidationEnvironment <- function() {
  packages <- c("Capr", "CirceR", "SqlRender")
  list(
    r_version = R.version.string,
    platform = R.version$platform,
    validation_packages = stats::setNames(lapply(packages, function(package) {
      if (requireNamespace(package, quietly = TRUE)) as.character(utils::packageVersion(package)) else "not_installed"
    }), packages)
  )
}

.studyAgentSlashPmcCompareValidationEnvironment <- function(server, local) {
  server_packages <- server$validation_packages %||% list(); local_packages <- local$validation_packages %||% list()
  package_comparison <- lapply(c("Capr", "CirceR", "SqlRender"), function(package) {
    server_version <- as.character(server_packages[[package]] %||% "unavailable")
    local_version <- as.character(local_packages[[package]] %||% "not_installed")
    server_major <- strsplit(server_version, "\\.")[[1]][1]
    local_major <- strsplit(local_version, "\\.")[[1]][1]
    list(package = package, server_version = server_version, local_version = local_version,
      major_match = identical(server_major, local_major) && !server_version %in% c("unavailable", "not_installed") && !local_version %in% c("unavailable", "not_installed"))
  })
  issues <- Filter(function(x) !isTRUE(x$major_match), package_comparison)
  list(status = if (length(issues)) "warning" else "compatible", server = server, local = local,
    package_comparison = package_comparison,
    warnings = if (length(issues)) lapply(issues, function(x) sprintf("%s server=%s local=%s", x$package, x$server_version, x$local_version)) else list())
}

.studyAgentSlashPmcConversionProvenance <- function(artifact_dir) {
  output_dir <- dirname(dirname(artifact_dir))
  role_dir <- basename(artifact_dir)
  conversion_dir <- file.path(output_dir, "phenotype-conversion", role_dir)
  snapshot_path <- file.path(conversion_dir, "source-snapshot.json")
  if (!file.exists(snapshot_path)) return(NULL)
  snapshot <- tryCatch(jsonlite::read_json(snapshot_path, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(snapshot)) return(NULL)
  composition_path <- file.path(conversion_dir, "composition-seed.json")
  mapping_path <- file.path(conversion_dir, "mapping-evidence.json")
  composition <- if (file.exists(composition_path)) tryCatch(jsonlite::read_json(composition_path, simplifyVector = FALSE), error = function(e) NULL) else NULL
  mapping <- if (file.exists(mapping_path)) tryCatch(jsonlite::read_json(mapping_path, simplifyVector = FALSE), error = function(e) NULL) else NULL
  list(source_phenotype_id = snapshot$phenotype_id %||% "", source_title = snapshot$title %||% "",
    source_revision = snapshot$source_revision %||% "", source_payload_sha256 = snapshot$source_payload_sha256 %||% "",
    composition_type = composition$composition_type %||% NULL,
    mapping_evidence_status = mapping$status %||% NULL,
    conversion_artifact_dir = conversion_dir)
}

.studyAgentSlashCirceDefinitionPrintFriendly <- function(cohort) {
  logic <- tryCatch(CirceR::cohortPrintFriendly(cohort), error = function(error) error)
  if (inherits(logic, "error")) return(logic)
  logic <- gsub("\\r\\n?", "\n", paste(as.character(logic), collapse = ""), perl = TRUE)
  concept_sets <- tryCatch(CirceR::conceptSetListPrintFriendly(cohort$ConceptSets %||% list()), error = function(error) error)
  if (inherits(concept_sets, "error")) return(logic)
  concept_sets <- gsub("\\r\\n?", "\n", paste(as.character(concept_sets), collapse = ""), perl = TRUE)
  if (!nzchar(trimws(concept_sets))) return(logic)
  paste0(logic, "\n\n### Concept Set Expressions\n\n", concept_sets)
}

.studyAgentSlashCirceDefinitionConsole <- function(markdown, max_column_width = 42L) {
  lines <- strsplit(gsub("\\r\\n?", "\\n", paste(as.character(markdown), collapse = ""), perl = TRUE), "\\n")[[1]]
  out <- character(0); i <- 1L
  parse_row <- function(value) trimws(strsplit(sub("^\\||\\|$", "", value), "\\|")[[1]])
  clip <- function(value, width) if (nchar(value, type = "width") > width) paste0(substr(value, 1L, max(1L, width - 3L)), "...") else value
  while (i <= length(lines)) {
    line <- lines[[i]]
    if (grepl("^### +", line)) { out <- c(out, paste0("== ", sub("^### +", "", line), " ==")); i <- i + 1L; next }
    is_table <- grepl("^\\|.*\\|$", line) && i < length(lines) && grepl("^\\|[ :|-]+\\|$", lines[[i + 1L]])
    if (!is_table) { out <- c(out, line); i <- i + 1L; next }
    header <- parse_row(line); rows <- list(); i <- i + 2L
    while (i <= length(lines) && grepl("^\\|.*\\|$", lines[[i]])) { rows[[length(rows) + 1L]] <- parse_row(lines[[i]]); i <- i + 1L }
    widths <- vapply(seq_along(header), function(col) min(max_column_width, max(c(nchar(header[[col]], type = "width"), vapply(rows, function(row) if (length(row) >= col) nchar(row[[col]], type = "width") else 0L, integer(1))))), integer(1))
    format_row <- function(row) paste(vapply(seq_along(header), function(col) sprintf(paste0("%-", widths[[col]], "s"), clip(if (length(row) >= col) row[[col]] else "", widths[[col]])), character(1)), collapse = "  ")
    out <- c(out, format_row(header), paste(vapply(widths, function(width) paste(rep("-", width), collapse = ""), character(1)), collapse = "  "), vapply(rows, format_row, character(1)), "")
  }
  paste(out, collapse = "\n")
}

.studyAgentSlashPmcApprovedConceptSetPrintFriendly <- function(artifact_dir, approval_path = file.path(artifact_dir, "concept-set-approval.json")) {
  if (!file.exists(approval_path)) return("")
  approval <- tryCatch(jsonlite::read_json(approval_path, simplifyVector = FALSE), error = function(error) NULL)
  preview <- approval$approval_preview %||% list()
  if (!length(preview)) return("")
  lines <- c("### Approved Concept-Set Review", "")
  for (item in preview) {
    label <- as.character(item$concept_set_name %||% "Concept set")
    name <- as.character(item$concept_name %||% "")
    concept_id <- as.character(item$concept_id %||% "")
    domain <- as.character(item$domain %||% "")
    policy <- as.character(item$policy %||% "")
    details <- c(name, if (nzchar(concept_id)) paste0("concept ", concept_id), domain, policy)
    details <- paste(details[nzchar(details)], collapse = "; ")
    lines <- c(lines, sprintf("- %s: %s", label, details))
  }
  paste(lines, collapse = "\n")
}

# Describe the confirmed guided lookback independently of Circe's print-friendly wording.
.studyAgentSlashPmcScopeExplanation <- function(scope) {
  x <- scope$drug_free_lookback
  if (!is.list(x) || !isTRUE(x$end_day == -1L) || !x$event_rule %in% c("starts", "overlaps")) return("")
  days <- suppressWarnings(as.integer(x$days))
  if (length(days) != 1L || is.na(days) || days < 1L) return("")
  name <- as.character(x$concept_set %||% "")
  if (length(name) != 1L || !nzchar(name)) return("")
  rule <- if (identical(x$event_rule, "overlaps")) {
    sprintf("starts on or before day -1 and ends on or after day -%s", days)
  } else {
    sprintf("starts on any day from -%s through -1", days)
  }
  paste(c("### Confirmed Scope: Drug-Free Lookback", "",
    sprintf("A candidate is excluded if a record in the reviewed %s concept set %s relative to index.", name, rule),
    "The window excludes index day. This rule is separate from prior continuous observation.",
    if (identical(x$event_rule, "overlaps")) "Records outside the observation period can count; Circe may infer a missing drug-exposure end date." else NULL,
    "This explanation describes the confirmed scope; review the generated definition and concept policy."), collapse = "\n")
}

.studyAgentSlashPmcEmit <- function(client, narrative, scope, concept_sets, artifact_dir, imported_definition_dir, write_json, readline_with_navigation = readline, approval_path = file.path(artifact_dir, "concept-set-approval.json"), role_label = "cohort") {
  requirement_ledger <- tryCatch(
    jsonlite::read_json(file.path(artifact_dir, "scope-authoring-requirements.json"), simplifyVector = FALSE),
    error = function(e) list()
  )
  reviewed_requirements <- requirement_ledger$reviewed_requirements %||% list()
  emitted <- .studyAgentSlashAcpPhenotypeMakeComputable(client, narrative_statement = narrative, confirmed_scope = TRUE,
    scope = scope, concept_review_mode = "provided_only", concept_sets = concept_sets,
    reviewed_requirements = reviewed_requirements)
  write_json(emitted, file.path(artifact_dir, "emission-response.json"))
  if (identical(emitted$status %||% "", "needs_additional_authoring")) {
    cat("ACP could not verify the saved requirement ledger under the current coverage contract. The saved scope, concept review, and approval remain in place. Review the item-level emission response; untyped older requirements are not automatically reclassified. Preserve these artifacts before starting a new scope review.\n")
  }
  if (!identical(emitted$status %||% "", "ok")) { cat(sprintf("ACP did not emit a definition (%s); review state is preserved in %s.\n", emitted$status %||% "unknown", artifact_dir)); return(list(action = "retry")) }
  validation <- emitted$validation %||% list(); server_environment <- validation$r_environment %||% list()
  local_environment <- .studyAgentSlashPmcLocalValidationEnvironment()
  conversion_provenance <- .studyAgentSlashPmcConversionProvenance(artifact_dir)
  if (!is.null(conversion_provenance)) write_json(conversion_provenance, file.path(artifact_dir, "conversion-provenance.json"))
  comparison <- .studyAgentSlashPmcCompareValidationEnvironment(server_environment, local_environment)
  write_json(local_environment, file.path(artifact_dir, "local-validation-environment.json"))
  write_json(comparison, file.path(artifact_dir, "validation-environment-comparison.json"))
  cat(sprintf("ACP technical validation: %s. R sourced the generated function, Capr wrote Circe JSON, and CirceR generated SQL.\n", validation$status %||% "reported"))
  if (identical(comparison$status, "warning")) cat(sprintf("Validation environment warning: %s. See %s.\n", paste(unlist(comparison$warnings), collapse = "; "), file.path(artifact_dir, "validation-environment-comparison.json")))
  capr <- emitted$capr %||% list(); writeLines(as.character(capr$source %||% ""), file.path(artifact_dir, "phenotype_definition.R"))
  circe <- emitted$circe_json %||% emitted$circeJson; cohort <- if (is.character(circe)) jsonlite::fromJSON(circe, simplifyVector = FALSE) else circe
  .studyAgentSlashValidateCohortDefinitionJson(cohort, "phenotype_make_computable result")
  readable <- .studyAgentSlashCirceDefinitionPrintFriendly(cohort)
  if (inherits(readable, "error")) cat(sprintf("Could not render a print-friendly Circe definition: %s\n", conditionMessage(readable))) else {
    readable <- paste(as.character(readable), collapse = "")
    scope_explanation <- .studyAgentSlashPmcScopeExplanation(scope)
    if (nzchar(scope_explanation)) readable <- paste(scope_explanation, readable, sep = "\n\n")
    approved_sets <- .studyAgentSlashPmcApprovedConceptSetPrintFriendly(artifact_dir, approval_path)
    if (nzchar(approved_sets)) readable <- paste(readable, approved_sets, sep = "\n\n")
    markdown_path <- file.path(artifact_dir, "cohort-definition-readable.md")
    writeLines(readable, markdown_path, useBytes = TRUE)
    console_readable <- .studyAgentSlashCirceDefinitionConsole(readable)
    readable_action <- tolower(trimws(as.character(readline_with_navigation("Readable cohort definition [v=view console; Enter=skip]: ") %||% "")))
    if (identical(readable_action, "v")) cat(console_readable, "\n", sep = "")
    cat(sprintf("Saved Markdown cohort definition to %s.\n", markdown_path))
  }
  atlas_config <- .studyAgentSlashAtlasReviewConfig()
  if (identical(as.character(validation$status %||% ""), "passed") && .studyAgentSlashAtlasReviewConfigured(atlas_config)) {
    atlas_choice <- tolower(trimws(as.character(readline_with_navigation("Open this validated cohort definition as an editable Atlas draft? [y/N]: ") %||% "")))
    if (atlas_choice %in% c("y", "yes")) {
      handoff <- tryCatch(
        .studyAgentSlashAtlasCreateCohortDraft(narrative, role_label, cohort, validation, artifact_dir, approval_path, write_json),
        error = function(error) error
      )
      if (inherits(handoff, "error")) {
        cat(sprintf("Could not open an Atlas cohort draft: %s. The validated R cohort remains unchanged.
", conditionMessage(handoff)))
      } else if (is.list(handoff)) {
        cat("
Atlas cohort draft created from the validated R artifact.
")
        cat("Open this URL to inspect or edit and save a normal Atlas cohort definition:

")
        cat(sprintf("%s

", handoff$atlas_url))
        cat("Atlas edits do not change the R workflow already selected. To use an Atlas edit in R, import it later as a database cohort.
")
      }
    }
  }
  id <- .studyAgentSlashStableImportedCohortId(.studyAgentSlashCanonicalCohortJson(cohort))
  imported <- .studyAgentSlashImportAcpCohortDefinition(list(phenotype_id = as.character(id), phenotype_name = narrative,
    justification = "Created through the review-gated phenotype_make_computable ACP flow.", circe_json = cohort), imported_definition_dir)
  imported$metadata$source_type <- "phenotype_make_computable"; imported$metadata$source_label <- "ACP phenotype_make_computable"; imported$metadata$artifact_dir <- artifact_dir; imported$metadata$validation <- validation; imported$metadata$validation_environment_comparison <- comparison
  imported$metadata$conversion_source_provenance <- conversion_provenance
  list(action = "handled", imported = list(imported), selected_source_ids = imported$source_id, selected_ids = imported$cohort_definition_id, records = list(imported$metadata))
}

.studyAgentSlashPmcReviewHandoff <- function(role_label, narrative, scope, review, client, artifact_dir, imported_definition_dir, readline_with_navigation, is_back_signal, write_json, download = TRUE, reviewed_requirements = list(), set_dialogue_context = function(...) invisible(NULL)) {
  is_back <- function(x) {
    is_back_signal(x) || tolower(trimws(as.character(x %||% ""))) %in% c("back", "/back")
  }
  review_phase <- "concept_review"
  preview <- list()
  prompt <- function(text) {
    set_dialogue_context(paste0(tolower(role_label), "_selection"), role_label, context = list(
      review_step = review_phase, active_prompt = text, role_statement = substr(narrative, 1L, 1000L),
      confirmed_scope = scope, candidate_count = review$candidate_count %||% NULL,
      search_runs = review$concept_provenance$search_runs %||% list(),
      reviewed_requirements = reviewed_requirements,
      policy_preview = head(preview, 20L), policy_preview_truncated = length(preview) > 20L,
      guidance_boundary = "Explain review options and policy consequences; do not select concepts or approve a policy for the user."
    ))
    x <- trimws(as.character(readline_with_navigation(text) %||% "")); if (is_back(x)) return("/back"); sub("^['\\\"](.*)['\\\"]$", "\\1", x)
  }
  urls <- review$review_urls %||% list()
  review_id <- trimws(as.character(review$review_id %||% ""))
  csv <- file.path(artifact_dir, "concept-review.csv")
  manifest <- file.path(artifact_dir, "concept-review-manifest.json")
  # Preserve the legacy paths when they belong to this review. A fresh ACP
  # review in the same role directory must never reuse or overwrite files from
  # an earlier review session.
  legacy_exists <- file.exists(csv) || file.exists(manifest)
  legacy_manifest <- if (file.exists(manifest)) tryCatch(jsonlite::read_json(manifest, simplifyVector = FALSE), error = function(e) NULL) else NULL
  legacy_review_id <- trimws(as.character(legacy_manifest$review_id %||% ""))
  if (legacy_exists && nzchar(review_id) && !identical(legacy_review_id, review_id)) {
    review_key <- gsub("[^A-Za-z0-9_-]", "_", review_id)
    review_dir <- file.path(artifact_dir, "reviews", review_key)
    dir.create(review_dir, recursive = TRUE, showWarnings = FALSE)
    csv <- file.path(review_dir, "concept-review.csv")
    manifest <- file.path(review_dir, "concept-review-manifest.json")
  }
  if (identical(review$status %||% "", "needs_additional_authoring")) {
    coverage <- review$scope_coverage %||% list()
    results <- coverage$results %||% list()
    blocked <- Filter(function(item) identical(item$status %||% "", "requires_additional_authoring"), results)
    cat("\nGuided Capr cannot create this cohort because these accepted requirements are outside its supported scope:\n")
    if (length(blocked)) {
      for (item in blocked) cat(sprintf("- %s\n", item$text %||% item$id %||% "Unspecified requirement"))
    } else {
      cat("- ACP did not provide item-level coverage details.\n")
    }
    cat("Continue through Atlas authoring or R-based Capr development, or revise the cohort statement and create flow.\n")
    cat(sprintf("Coverage report: %s\n", file.path(artifact_dir, "concept-review-response.json")))
    cat(sprintf("Accepted requirement ledger: %s\n", file.path(artifact_dir, "scope-authoring-requirements.json")))
    return(list(action = "retry"))
  }
  if (!identical(review$status %||% "", "needs_concept_review")) { cat(sprintf("ACP returned %s; inspect %s before retrying.\n", review$status %||% "an unexpected response", artifact_dir)); return(list(action = "retry")) }
  download_review <- function(when_missing = FALSE) {
    if (!isTRUE(download) && !isTRUE(when_missing)) return(invisible(NULL))
    if (!file.exists(csv) && nzchar(as.character(urls$candidates_csv %||% ""))) {
      slashOhdsiAcpClient::acp_download(client, urls$candidates_csv, csv)
    }
    if (!file.exists(manifest) && nzchar(as.character(urls$manifest %||% ""))) {
      slashOhdsiAcpClient::acp_download(client, urls$manifest, manifest)
    }
    invisible(NULL)
  }
  atlas_call <- function(action) {
    tryCatch(action(), error = function(error) {
      cat(sprintf("Atlas review could not continue: %s\n", conditionMessage(error)))
      cat("Your saved concept-review state is unchanged. Check Atlas/WebAPI credentials or connectivity, then choose `resume` or another review option.\n")
      list(status = "error")
    })
  }
  .studyAgentSlashPmcSaveState(artifact_dir, role_label, narrative, scope, review, "awaiting_review", write_json, reviewed_requirements)
  multi_atlas <- atlas_call(function() .studyAgentSlashAtlasAdvanceMultiReview(
    role_label, narrative, scope, review, artifact_dir, write_json,
    prompt = prompt, initialize = FALSE
  ))
  if (identical(multi_atlas$status %||% "", "error")) return(list(action = "retry"))
  if (identical(multi_atlas$status %||% "", "accepted")) {
    sets <- multi_atlas$concept_sets
    preview <- unlist(lapply(sets, function(set) lapply(set$items, function(item) list(
      concept_set_name = set$name, concept_id = item$concept_id, concept_name = "Atlas accepted snapshot",
      domain = item$domain, policy = if (isTRUE(item$is_excluded)) "Exclude" else "Include"))), recursive = FALSE)
    .studyAgentSlashPmcPrintPreview(preview)
    approval_path <- file.path(artifact_dir, "concept-set-approval.json")
    write_json(list(
      review_id = review$review_id %||% NULL,
      source = "atlas_external_multi_review",
      atlas_review = multi_atlas$handoff,
      concept_sets = sets,
      approval_preview = preview
    ), approval_path)
    cat(sprintf("All %s Atlas concept-set reviews are accepted. Exact policy object saved to %s.\n", length(sets), approval_path))
    return(.studyAgentSlashPmcEmit(client, narrative, scope, sets, artifact_dir,
      imported_definition_dir, write_json, readline_with_navigation, approval_path = approval_path, role_label = role_label))
  }
  if (identical(multi_atlas$status %||% "", "awaiting_atlas_review")) {
    .studyAgentSlashAtlasPrintLaneInstructions(role_label, narrative, multi_atlas)
    next_step <- tolower(prompt("\nType `resume` after saving in Atlas, or `options` to return to the cohort-source menu: "))
    if (identical(next_step, "resume")) return(list(action = "resume"))
    return(list(action = "retry"))
  }
  if (identical(multi_atlas$status %||% "", "different_review")) {
    cat("A multi-criterion Atlas review belongs to an earlier R review and will not be reused for this new scope.\n")
  }
  atlas_review <- .studyAgentSlashAtlasAcceptedReview(artifact_dir, write_json, review$review_id %||% "")
  if (identical(atlas_review$status %||% "", "accepted")) {
    sets <- .studyAgentSlashPmcExternalSets(
      atlas_review$expression_path,
      narrative,
      fallback_domain = .studyAgentSlashPmcScopeDomain(atlas_review$handoff$scope %||% list())
    )
    preview <- unlist(lapply(sets, function(set) lapply(set$items, function(item) list(
      concept_set_name = set$name, concept_id = item$concept_id, concept_name = "Atlas accepted snapshot",
      domain = item$domain, policy = if (isTRUE(item$is_excluded)) "Exclude" else "Include"))), recursive = FALSE)
    .studyAgentSlashPmcPrintPreview(preview)
    approval_path <- file.path(artifact_dir, "concept-set-approval.json")
    write_json(list(
      review_id = review$review_id %||% NULL,
      source = "atlas_external_review",
      atlas_review = atlas_review$handoff,
      concept_sets = sets,
      approval_preview = preview
    ), approval_path)
    cat(sprintf("Atlas accepted review revision %s (checksum %s). Exact policy object saved to %s.\n",
      atlas_review$handoff$review_revision %||% "unknown",
      atlas_review$handoff$expression_checksum %||% "unknown", approval_path))
    return(.studyAgentSlashPmcEmit(client, narrative, scope, sets, artifact_dir,
      imported_definition_dir, write_json, readline_with_navigation, approval_path = approval_path, role_label = role_label))
  }
  if (identical(atlas_review$status %||% "", "different_review")) {
    cat("A completed Atlas review belongs to an earlier R review and will not be reused for this new scope.\n")
  }
  cat(sprintf("\nConcept review ready - %s cohort.\n\n", role_label))
  concept_guidance <- Filter(function(item) identical(item$disposition %||% "scope_logic", "concept_review"), reviewed_requirements)
  if (length(concept_guidance)) {
    cat("Consider these reviewed clinical requirements when selecting concepts:\n")
    for (item in concept_guidance) cat(sprintf("- %s\n", item$text %||% ""))
    cat("Concept inclusion and policy require your explicit approval.\n\n")
  }
  index_guidance <- Filter(function(item) identical(item$kind %||% "", "index_event") && identical(item$disposition %||% "scope_logic", "scope_logic"), reviewed_requirements)
  if (length(index_guidance)) {
    cat("Review whether the selected concepts represent the clinical content of these index requirements. Cohort rules remain in the confirmed scope:\n")
    for (item in index_guidance) cat(sprintf("- %s\n", item$text %||% ""))
    cat("\n")
  }
  runs <- review$concept_provenance$search_runs %||% list()
  for (run in runs) {
    label <- run$concept_set_name %||% "candidate search"
    returned <- run$returned_count %||% run$count %||% 0
    matched <- run$matched_count %||% "an unknown number of"
    suffix <- if (isTRUE(run$truncated)) " (limited results)" else ""
    fallback <- if (identical(run$candidate_kind %||% "", "classification_ancestor")) " [classification-ancestor fallback; review only]" else ""
    cat(sprintf("- %s: showing %s of %s matching concepts%s%s.\n", label, returned, matched, suffix, fallback))
  }
  zero <- identical(as.integer(review$candidate_count %||% 0L), 0L)
  atlas_action <- .studyAgentSlashAtlasReviewConfigured()
  exact_truncated <- Filter(function(run) isTRUE(run$truncated) && identical(run$matched_count_status %||% "", "exact") && !is.null(run$matched_count), runs)
  max_exact <- if (length(exact_truncated)) max(vapply(exact_truncated, function(run) as.integer(run$matched_count), integer(1))) else 0L
  expansion <- if (max_exact > 0L && max_exact <= 500L) "full=request complete available set" else if (max_exact > 500L) "max500=request largest ACP slice" else ""
  if (zero) {
    if (isTRUE(atlas_action)) {
      cat("No local candidates were found. Atlas vocabulary review is recommended; you can also revise the term or resume later.\n\n")
    } else {
      cat("No local candidates were found. You can revise the term or stop and resume later.\n\n")
    }
  } else {
    if (nzchar(expansion)) cat(sprintf("This is a limited review. Choose %s to retrieve more candidates.\n\n", expansion))
    cat("Atlas review is recommended. CSV review is also available.\n\n")
    cat("Review files were saved so you can resume later.\n\n")
  }
  # Atlas remains a useful, explicitly reviewed fallback when the bounded R
  # retrieval returned no candidates. The empty candidate slice only disables
  # CSV review; it must not prevent the reviewer from searching the normal
  # Atlas vocabulary explorer with the confirmed scope as guidance.
  action_prompt <- .studyAgentSlashPmcReviewActionPrompt(zero, atlas_action, expansion)
  action <- tolower(prompt(action_prompt))
  if (is_back(action)) return(list(action = "retry"))
  request_expansion <- (identical(action, "full") && max_exact > 0L && max_exact <= 500L) || (identical(action, "max500") && max_exact > 500L)
  if (request_expansion) {
    requested_limit <- if (identical(action, "full")) max_exact else 500L
    request <- list(narrative_statement = narrative, confirmed_scope = TRUE, scope = scope,
      concept_review_mode = "required", concept_build_mode = "search_only", review_delivery = "session",
      candidate_limit = as.integer(requested_limit), concept_sets = list(),
      reviewed_requirements = reviewed_requirements)
    write_json(request, file.path(artifact_dir, "concept-review-expanded-request.json"))
    expanded <- .studyAgentSlashAcpPhenotypeMakeComputable(client, narrative_statement = narrative,
      confirmed_scope = TRUE, scope = scope, concept_review_mode = "required",
      review_delivery = "session", candidate_limit = requested_limit,
      reviewed_requirements = reviewed_requirements)
    write_json(expanded, file.path(artifact_dir, "concept-review-expanded-response.json"))
    return(.studyAgentSlashPmcReviewHandoff(role_label, narrative, scope, expanded, client, artifact_dir,
      imported_definition_dir, readline_with_navigation, is_back_signal, write_json, download = TRUE,
      reviewed_requirements = reviewed_requirements, set_dialogue_context = set_dialogue_context))
  }
  if (identical(action, "revise")) {
    revised_term <- prompt(sprintf("Clinical search term [%s]: ", scope$index_event %||% ""))
    if (is_back(revised_term)) return(list(action = "retry"))
    if (!nzchar(revised_term)) {
      cat("Enter a clinical search term to revise this review.\n")
      return(list(action = "retry"))
    }
    revised_scope <- scope
    revised_scope$index_event <- revised_term
    request <- list(narrative_statement = narrative, confirmed_scope = TRUE, scope = revised_scope,
      concept_review_mode = "required", concept_build_mode = "search_only", review_delivery = "session",
      candidate_limit = as.integer(review$candidate_limit %||% 20L), concept_sets = list(),
      reviewed_requirements = reviewed_requirements)
    write_json(request, file.path(artifact_dir, "concept-review-revised-request.json"))
    revised <- tryCatch(
      .studyAgentSlashAcpPhenotypeMakeComputable(client, narrative_statement = narrative,
        confirmed_scope = TRUE, scope = revised_scope, concept_review_mode = "required",
        review_delivery = "session", candidate_limit = as.integer(review$candidate_limit %||% 20L),
        reviewed_requirements = reviewed_requirements),
      error = function(error) error
    )
    if (inherits(revised, "error")) {
      cat(sprintf("Could not rerun concept retrieval: %s\n", conditionMessage(revised)))
      return(list(action = "retry"))
    }
    write_json(revised, file.path(artifact_dir, "concept-review-revised-response.json"))
    return(.studyAgentSlashPmcReviewHandoff(role_label, narrative, revised_scope, revised, client, artifact_dir,
      imported_definition_dir, readline_with_navigation, is_back_signal, write_json, download = TRUE,
      reviewed_requirements = reviewed_requirements, set_dialogue_context = set_dialogue_context))
  }
  if (identical(action, "later")) { download_review(when_missing = TRUE); return(list(action = "retry")) }
  if (identical(action, "atlas") && atlas_action) {
    multi_atlas <- atlas_call(function() .studyAgentSlashAtlasAdvanceMultiReview(
      role_label, narrative, scope, review, artifact_dir, write_json,
      prompt = prompt, initialize = TRUE
    ))
    if (identical(multi_atlas$status %||% "", "error")) return(list(action = "retry"))
    if (identical(multi_atlas$status %||% "", "awaiting_atlas_review")) {
      .studyAgentSlashAtlasPrintLaneInstructions(role_label, narrative, multi_atlas)
      next_step <- tolower(prompt("\nType `resume` after saving in Atlas, or `options` to return to the cohort-source menu: "))
      if (identical(next_step, "resume")) return(list(action = "resume"))
      return(list(action = "retry"))
    }
    if (identical(multi_atlas$status %||% "", "cancelled")) return(list(action = "retry"))
    handoff <- atlas_call(function() .studyAgentSlashAtlasCreateReviewHandoff(role_label, narrative, scope, review, artifact_dir, write_json, prompt))
    if (identical(handoff$status %||% "", "error")) return(list(action = "retry"))
    if (is.null(handoff)) return(list(action = "retry"))
    cat(sprintf("\nAtlas review request created for the %s cohort definition.\n", toupper(role_label)))
    cat(sprintf("Working statement: %s\n\n", narrative))
    cat("*** NEXT STEPS ***\n")
    cat("1. Copy this entire Atlas URL and paste it into a new browser tab or window:\n\n")
    cat(sprintf("%s\n\n", handoff$review_url))
    cat("2. Curate the concept set using Atlas features and the Atlas `/ohdsi` helper.\n")
    cat("3. Save the concept set in Atlas.\n")
    cat(sprintf("4. Return here and choose `resume` at Source for %s cohort.\n\n", role_label))
    cat("R will use only the immutable Atlas snapshot recorded after that save.\n")
    repeat {
      next_step <- tolower(prompt("\nType `resume` after following the steps above, or `options` for other options: "))
      if (is_back(next_step) || next_step %in% c("options", "option")) return(list(action = "retry"))
      if (identical(next_step, "resume")) return(list(action = "resume"))
      cat("Type `resume` after saving in Atlas, or `options` to return to the cohort-source menu.\n")
    }
  }
  if (action %in% c("source", "scope", "")) return(list(action = "retry"))
  if (identical(action, "csv") && !zero) {
    review_phase <- "concept_csv_review"
    if (as.integer(review$candidate_count %||% 0L) > 500L && !identical(prompt("This CSV has more than 500 candidates; Atlas is recommended. Download anyway [type DOWNLOAD]: "), "DOWNLOAD")) return(list(action = "retry"))
    downloaded <- tryCatch(download_review(when_missing = TRUE), error = function(error) error)
    if (inherits(downloaded, "error")) {
      cat(sprintf("Could not download review files: %s\n", conditionMessage(downloaded)))
      return(list(action = "retry"))
    }
    if (!file.exists(csv) || !file.exists(manifest)) {
      cat(sprintf("Review files are unavailable locally. Expected CSV: %s; manifest: %s. Retry after ACP review artifacts are available.\n", csv, manifest))
      return(list(action = "retry"))
    }
    cat(sprintf("\nOpen and review the candidate CSV: %s\n", csv))
    cat("Mark `x` in `review_include_concept` for each concept to keep, then save the CSV. Review any existing marks before continuing; no concept is approved automatically.\n")
    repeat {
      chosen <- prompt("After completing your edits and saving the CSV, return here and choose:\n  Enter: use the CSV shown above\n  A file path: use a different saved CSV\n  /csv-help: view review instructions\n  /back: return to cohort-source selection\n")
      if (is_back(chosen)) return(list(action = "retry"))
      if (tolower(chosen) %in% c("csv-help", "/csv-help")) {
        cat("\nCSV review instructions:\n")
        cat("- Review each candidate's concept name, domain, and evidence. Mark x in review_include_concept for each concept to include; leave unselected rows unmarked.\n")
        cat("- Optional: mark x in review_include_descendants or review_include_mapped only for an included concept when that policy is intended.\n")
        cat("- To exclude a concept, mark x in review_exclude_concepts; the corresponding exclusion descendant and mapped columns are optional. Do not mark a row both included and excluded.\n")
        cat("- Save the CSV without changing its candidate identity columns. Return to R and press Enter for the displayed path, or enter the path to your saved copy. You will review and explicitly approve the resulting policy.\n\n")
        next
      }
      if (!nzchar(chosen)) chosen <- csv
      break
    }
    converted <- .studyAgentSlashPmcReviewCsv(chosen, manifest, review$review_id %||% ""); sets <- converted$concept_sets; preview <- converted$approval_preview
  } else if (identical(action, "json")) {
    repeat {
      chosen <- prompt("File path to Atlas or ACP concept-set JSON [/back returns to cohort-source selection]: ")
      if (is_back(chosen)) return(list(action = "retry"))
      parsed <- tryCatch(.studyAgentSlashPmcExternalSets(chosen, narrative), error = function(e) e)
      if (!inherits(parsed, "error")) { sets <- parsed; break }
      cat(sprintf("Concept-set JSON could not be used: %s. Enter a valid file path or /back.\n", conditionMessage(parsed)))
    }
    preview <- unlist(lapply(sets, function(set) lapply(set$items, function(item) list(concept_set_name = set$name, concept_id = item$concept_id, concept_name = "external JSON", domain = item$domain, policy = if (isTRUE(item$is_excluded)) "Exclude" else "Include"))), recursive = FALSE)
  } else return(list(action = "retry"))
  .studyAgentSlashPmcPrintPreview(preview); approval_path <- file.path(artifact_dir, "concept-set-approval.json")
  review_phase <- "concept_policy_approval"
  write_json(list(review_id = review$review_id %||% NULL, concept_sets = sets, approval_preview = preview), approval_path)
  cat(sprintf("Exact policy object saved to %s.\n", approval_path))
  repeat {
    decision <- prompt("Type APPROVE to accept this exact concept-set policy, or REVISE to return to concept review: ")
    if (is_back(decision) || identical(decision, "REVISE")) {
      return(.studyAgentSlashPmcReviewHandoff(role_label, narrative, scope, review, client, artifact_dir,
        imported_definition_dir, readline_with_navigation, is_back_signal, write_json,
        download = FALSE, reviewed_requirements = reviewed_requirements, set_dialogue_context = set_dialogue_context))
    }
    if (identical(decision, "APPROVE")) break
    cat("Type APPROVE to accept the policy or REVISE to change your review.\n")
  }
  .studyAgentSlashPmcEmit(client, narrative, scope, sets, artifact_dir, imported_definition_dir, write_json, readline_with_navigation, role_label = role_label)
}

.studyAgentSlashCreateComputableRoleSelection <- function(role_label, role_statement, client, output_dir, imported_definition_dir, interactive = TRUE, readline_with_navigation = readline, is_back_signal = function(value) FALSE, write_json = function(x, path) jsonlite::write_json(x, path, pretty = TRUE, auto_unbox = TRUE), resume_saved_review = FALSE, offer_scope_draft = FALSE, set_dialogue_context = function(...) invisible(NULL), incidence_outcome_guidance = FALSE) {
  artifact_dir <- file.path(output_dir, "phenotype-make-computable", tolower(role_label)); state_path <- .studyAgentSlashPmcStatePath(artifact_dir)
  if (!file.exists(state_path)) {
    legacy_response <- file.path(artifact_dir, "concept-review-response.json")
    legacy_scope <- file.path(artifact_dir, "confirmed-scope.json")
    if (file.exists(legacy_response) && file.exists(legacy_scope)) {
      recovered_review <- tryCatch(jsonlite::read_json(legacy_response, simplifyVector = FALSE), error = function(e) NULL)
      recovered_scope <- tryCatch(jsonlite::read_json(legacy_scope, simplifyVector = FALSE), error = function(e) NULL)
      if (is.list(recovered_review) && is.list(recovered_scope) && identical(recovered_review$status %||% "", "needs_concept_review")) {
        .studyAgentSlashPmcSaveState(artifact_dir, role_label, recovered_review$narrative_statement %||% role_statement,
          recovered_scope, recovered_review, "awaiting_review", write_json)
      }
    }
  }
  if (file.exists(state_path)) {
    state <- tryCatch(jsonlite::read_json(state_path, simplifyVector = FALSE), error = function(e) NULL)
    if (is.list(state) && identical(state$status %||% "", "awaiting_review")) {
      set_dialogue_context(paste0(tolower(role_label), "_selection"), role_label, context = list(
        review_step = "saved_concept_review", role_statement = state$narrative_statement %||% role_statement,
        confirmed_scope = state$scope, review_status = state$status,
        candidate_count = state$review$candidate_count %||% NULL,
        guidance_boundary = "Explain resume and new review options without making the choice for the user."
      ))
      if (isTRUE(resume_saved_review)) {
        return(.studyAgentSlashPmcReviewHandoff(role_label, state$narrative_statement, state$scope, state$review, client, artifact_dir, imported_definition_dir, readline_with_navigation, is_back_signal, write_json, download = FALSE, reviewed_requirements = state$reviewed_requirements %||% list(), set_dialogue_context = set_dialogue_context))
      }
      choice <- tolower(trimws(as.character(readline_with_navigation(sprintf("Saved %s review found\n  Options: `resume` continue the saved review (default), `new` start a new definition, `source` choose another source, or `/back`: ", role_label)) %||% "")))
      if (is_back_signal(choice)) return(choice)
      if (choice %in% c("resume", "")) return(.studyAgentSlashPmcReviewHandoff(role_label, state$narrative_statement, state$scope, state$review, client, artifact_dir, imported_definition_dir, readline_with_navigation, is_back_signal, write_json, download = FALSE, reviewed_requirements = state$reviewed_requirements %||% list(), set_dialogue_context = set_dialogue_context))
      if (identical(choice, "source")) return(list(action = "retry"))
    }
  }
  .studyAgentSlashCreateComputableRoleSelectionFresh(
    role_label = role_label,
    role_statement = role_statement,
    client = client,
    output_dir = output_dir,
    imported_definition_dir = imported_definition_dir,
    interactive = interactive,
    readline_with_navigation = readline_with_navigation,
    is_back_signal = is_back_signal,
    write_json = write_json,
    offer_scope_draft = offer_scope_draft,
    set_dialogue_context = set_dialogue_context,
    incidence_outcome_guidance = incidence_outcome_guidance
  )
}

.studyAgentSlashPmcPrintScope <- function(scope) {
  cat("\nScope to confirm:\n")
  cat(sprintf("- Index event: %s\n", scope$index_event %||% ""))
  for (name in names(scope$criterion_domains %||% list())) cat(sprintf("- Criterion: %s (%s)\n", name, scope$criterion_domains[[name]]))
  for (name in names(scope$criterion_vocabularies %||% list())) cat(sprintf("- Vocabulary restriction: %s = %s\n", name, paste(unlist(scope$criterion_vocabularies[[name]]), collapse = ", ")))
  cat(sprintf("- Entry-event limit: %s\n- Prior observation: %s days\n- Index-day boundary: %s\n- Windows: %s\n- Exit strategy: %s\n- Visit overlap: %s\n", scope$entry_limit %||% "", scope$prior_observation %||% "", scope$index_day_boundary %||% "", scope$windows %||% "", if (is.list(scope$exit_strategy)) jsonlite::toJSON(scope$exit_strategy, auto_unbox = TRUE) else scope$exit_strategy %||% "", scope$visit_overlap %||% FALSE))
  if (is.list(scope$drug_free_lookback)) {
    x <- scope$drug_free_lookback
    cat(sprintf("- Drug-free lookback: no %s exposure records that %s in days -%s to %s relative to index\n", x$concept_set %||% "", x$event_rule %||% "", x$days %||% "", x$end_day %||% ""))
  }
  if (is.list(scope$supporting_condition_occurrence)) {
    x <- scope$supporting_condition_occurrence
    cat(sprintf("- Supporting Condition: %s, %s to %s days relative to %s\n", x$concept_set %||% "", x$start_days %||% "", x$end_days %||% "", x$anchor %||% ""))
  }
  if (!is.null(scope$multi_domain_entry_policy)) cat(sprintf("- Multi-domain policy: %s\n", scope$multi_domain_entry_policy))
}

.studyAgentSlashPrintPhenotypePresentation <- function(preparation) {
  presentation <- preparation$presentation %||% list()
  readiness <- preparation$readiness %||% list()
  cat(sprintf("\n%s\n", as.character(presentation$title %||% preparation$phenotype_id %||% "Phenotype candidate")))
  cat(sprintf("Source: %s\n", as.character(presentation$source %||% "Unknown")))
  cat(sprintf("Use path: %s\n", as.character(readiness$action_class %||% presentation$use_mode %||% "unknown")))
  source_payload <- (preparation$source_snapshot %||% list())$source_payload %||% list()
  if (identical(as.character(presentation$source %||% ""), "OHDSI Phenotype Library") && is.list(source_payload) && is.list(source_payload$PrimaryCriteria)) {
    readable <- .studyAgentSlashCirceDefinitionPrintFriendly(source_payload)
    if (!inherits(readable, "error")) {
      readable <- .studyAgentSlashCirceDefinitionConsole(readable)
      cat("Executable OHDSI definition (fixed-width console rendering):\n", readable, "\n", sep = "")
    } else {
      summary <- trimws(as.character(presentation$plain_language_summary %||% ""))
      if (nzchar(summary)) cat(sprintf("Definition summary:\n%s\n", summary))
    }
  } else {
    summary <- trimws(as.character(presentation$plain_language_summary %||% ""))
    if (nzchar(summary)) cat(sprintf("Source algorithm narrative (evidence only; it may contain source-specific code-list names or record-type fields and is not executable OHDSI logic):\n%s\n", summary))
  }
  mapping <- preparation$mapping_evidence %||% list()
  coverage <- mapping$coverage %||% list()
  if (identical(mapping$status %||% "", "ok")) {
    cat(sprintf("Mapping evidence: %s mapped, %s ambiguous, %s unmatched source code(s); review is required.\n", coverage$mapped_code_count %||% 0L, coverage$ambiguous_mapping_count %||% 0L, coverage$unmatched_source_code_count %||% 0L))
  } else if (identical(mapping$status %||% "", "unavailable")) {
    cat("Mapping evidence: OMOP vocabulary lookup was unavailable; do not infer mapping coverage.\n")
  } else if (identical(mapping$status %||% "", "not_requested")) {
    cat("Mapping evidence: OMOP vocabulary lookup was not requested; source codes remain review evidence only.\n")
  }
  unsupported_systems <- Filter(function(x) {
    as.integer(x$code_count %||% 0L) > 0L && as.character(x$mapping_support %||% "") %in% c("unavailable", "not_applicable")
  }, readiness$code_systems %||% list())
  if (length(unsupported_systems)) {
    cat("The phenotype's source concept codes are not mappable to standard concepts in the ACP server's local vocabulary. You can look at them manually for suggestions (evidence) only. Adapting this definition will involve creating new concept sets.\n")
  }
  composition <- preparation$composition_seed %||% NULL
  if (is.list(composition) && identical(composition$status %||% "", "unconfirmed")) {
    cat("Proposed relationship (requires confirmation):\n")
    for (component in composition$components %||% list()) cat(sprintf("- %s: %s\n", as.character(component$role %||% "component"), as.character(component$label %||% "")))
    relationship <- composition$relationship %||% list()
    cat(sprintf("- Relationship: %s (%s -> %s)\n", as.character(relationship$type %||% ""), as.character(relationship$anchor %||% ""), as.character(relationship$target %||% "")))
    decisions <- composition$unresolved_decisions %||% list()
    if (length(decisions)) { cat("You must decide:\n"); for (decision in decisions) cat(sprintf("- %s\n", as.character(decision))) }
  }
  for (group in preparation$component_recommendations %||% list()) {
    candidates <- group$candidates %||% list()
    if (length(candidates)) { cat(sprintf("Suggested phenotypes for %s (%s):\n", as.character(group$role %||% "component"), as.character(group$query %||% ""))); for (candidate in candidates) { card <- candidate$presentation %||% list(); cat(sprintf("- %s [%s; %s] %s\n", as.character(candidate$phenotype_name %||% candidate$phenotype_id %||% ""), as.character(candidate$phenotype_id %||% ""), as.character(candidate$computability_status %||% ""), as.character(card$plain_language_summary %||% candidate$short_description %||% ""))) } }
    else if (identical(group$status %||% "", "no_candidates")) cat(sprintf("No indexed phenotype suggestions were returned for %s (%s); continue with the confirmed scope and concept review.\n", as.character(group$role %||% "component"), as.character(group$query %||% "")))
    else if (identical(group$status %||% "", "unavailable")) cat(sprintf("Follow-on phenotype search was unavailable for %s (%s); no substitute was selected.\n", as.character(group$role %||% "component"), as.character(group$query %||% "")))
  }
  invisible(preparation)
}

.studyAgentSlashPrintPhenotypeSourceEvidence <- function(preparation, maximum_values_per_group = 100L) {
  source <- (preparation$source_snapshot %||% list())$source_payload %||% list()
  algorithm <- source$algorithm %||% list()
  groups <- algorithm$assocCodes %||% list()
  if (!is.list(groups) || !length(groups)) {
    cat("No source code or text-value groups are available for this candidate.\n")
    return(invisible(NULL))
  }
  cat("\n== Source code/text evidence (review context only) ==\n")
  for (group in groups) {
    if (!is.list(group)) next
    values <- vapply(group$codes %||% list(), function(item) trimws(as.character(item$code %||% item)), character(1))
    values <- values[nzchar(values)]
    label <- trimws(as.character(group$description %||% group$otherCodeType %||% ""))
    if (!nzchar(label)) label <- sprintf("CIPHER code type %s%s", as.character(group$codeType %||% "unknown"), if (!is.null(group$subCodeType)) sprintf(" / subtype %s", as.character(group$subCodeType)) else "")
    cat(sprintf("- %s: %s value(s)\n", label, length(values)))
    if (length(values)) {
      shown <- head(values, maximum_values_per_group)
      cat(sprintf("  %s%s\n", paste(shown, collapse = ", "), if (length(values) > length(shown)) sprintf(" ... [%s additional value(s) omitted]", length(values) - length(shown)) else ""))
    }
  }
  cat("These values are source evidence only. Text snippets are not automatically mapped or used as a concept set.\n")
  invisible(NULL)
}

.studyAgentSlashPreviewPhenotypeCandidate <- function(client, phenotype_id, role_label, workflow_type,
                                                      check_vocabulary_database = TRUE) {
  phenotype_id <- trimws(as.character(phenotype_id %||% ""))
  if (!nzchar(phenotype_id)) stop("Selected ACP recommendation has no stable phenotype_id.")
  preparation <- .studyAgentSlashAcpPhenotypeConversionPrepare(
    client = client,
    phenotype_id = phenotype_id,
    recommendation_context = list(recommendation_role = tolower(role_label), workflow_type = workflow_type),
    check_vocabulary_database = check_vocabulary_database
  )
  if (!identical(as.character(preparation$status %||% ""), "ok")) {
    stop("ACP could not prepare a candidate preview.")
  }
  .studyAgentSlashPrintPhenotypePresentation(preparation)
  invisible(preparation)
}

.studyAgentSlashPreparePhenotypeConversion <- function(client, phenotype_id, role_label,
                                                        output_dir, workflow_type,
                                                        check_vocabulary_database = TRUE, display = TRUE,
                                                        write_json = function(x, path) jsonlite::write_json(x, path, pretty = TRUE, auto_unbox = TRUE)) {
  phenotype_id <- trimws(as.character(phenotype_id %||% ""))
  if (!nzchar(phenotype_id)) stop("Provide a non-empty phenotype_id.")
  artifact_dir <- file.path(output_dir, "phenotype-conversion", tolower(role_label))
  dir.create(artifact_dir, recursive = TRUE, showWarnings = FALSE)
  preparation <- .studyAgentSlashAcpPhenotypeConversionPrepare(
    client = client, phenotype_id = phenotype_id,
    recommendation_context = list(recommendation_role = tolower(role_label), workflow_type = workflow_type),
    check_vocabulary_database = check_vocabulary_database
  )
  if (!identical(as.character(preparation$status %||% ""), "ok")) stop("ACP could not prepare the selected phenotype for review.")
  write_json(preparation, file.path(artifact_dir, "preparation-package.json"))
  snapshot <- preparation$source_snapshot %||% list()
  write_json(snapshot, file.path(artifact_dir, "source-snapshot.json"))
  write_json(preparation$presentation %||% list(), file.path(artifact_dir, "presentation.json"))
  write_json(preparation$readiness %||% list(), file.path(artifact_dir, "readiness.json"))
  write_json(preparation$mapping_evidence %||% list(), file.path(artifact_dir, "mapping-evidence.json"))
  write_json(preparation$composition_seed %||% list(), file.path(artifact_dir, "composition-seed.json"))
  write_json(preparation$component_recommendations %||% list(), file.path(artifact_dir, "component-recommendations.json"))
  write_json(list(schema_version = 1L, phenotype_id = phenotype_id, role_label = role_label,
    workflow_type = workflow_type, next_action = preparation$next_action %||% "",
    source_payload_sha256 = snapshot$source_payload_sha256 %||% ""),
    file.path(artifact_dir, "conversion-state.json"))
  if (isTRUE(display)) .studyAgentSlashPrintPhenotypePresentation(preparation)
  preparation$artifact_dir <- artifact_dir
  source_payload <- snapshot$source_payload %||% NULL
  if (is.list(source_payload) && length(source_payload)) write_json(source_payload, file.path(artifact_dir, "source-definition.json"))
  preparation
}
