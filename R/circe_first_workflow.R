# Bounded interactive adapter. ACP remains the authority for all review gates.
.studyAgentSlashCirceFirstWorkflow <- function(role_label, role_statement, client, output_dir,
                                              imported_definition_dir, readline_with_navigation,
                                              is_back_signal, call_flow = NULL,
                                              set_dialogue_context = function(...) invisible(NULL)) {
  if (is.null(call_flow)) {
    call_flow <- function(action, ...) {
      name <- switch(action, capabilities = "acp_circe_capabilities", assess_scope = "acp_assess_circe_scope", retrieve = "acp_retrieve_circe_candidates", assess_policy = "acp_assess_circe_policy",
                     draft = "acp_construct_circe_draft", assess_review = "acp_assess_circe_review",
                     check = "acp_check_circe_review", approve = "acp_approve_circe_expression")
      getExportedValue("slashOhdsiAcpClient", name)(client, ...)
    }
  }
  capabilities <- tryCatch(call_flow("capabilities"), error = function(e) list(status = "unavailable"))
  patterns <- if (is.list(capabilities)) capabilities$patterns %||% list() else list()
  relevant <- Filter(function(item) identical(item$id, "drug_condition_age_overlap_v1"), patterns)
  if (!identical(capabilities$status %||% "", "available") || length(relevant) != 1L || !isTRUE(relevant[[1L]]$operation_available)) {
    stop("The bounded Circe tools are unavailable or incompatible. Restart MCP and ACP after updating them.")
  }
  root <- file.path(output_dir, "phenotype-make-computable", tolower(role_label), "circe-first")
  workflow_env <- environment()
  ask <- function(message) {
    current <- get0("state", envir = workflow_env, inherits = FALSE, ifnotfound = NULL)
    proposed <- get0("scope", envir = workflow_env, inherits = FALSE, ifnotfound = NULL)
    set_dialogue_context(paste0(tolower(role_label), "_selection"), role_label, context = list(
      review_step = if (is.list(current)) paste0("circe_", current$stage) else "circe_scope_capture",
      active_prompt = substr(message, 1L, 500L),
      scope = if (is.list(current)) current$scope else proposed,
      coverage_status = if (is.list(current)) current$last_technical_check$coverage$status %||% "not_checked" else "not_checked",
      technical_status = if (is.list(current)) current$last_technical_check$technical_validation %||% "not_checked" else "not_checked",
      capabilities = list(status = capabilities$status, runtime_compatibility = capabilities$runtime_compatibility,
                          vocabulary_provider = capabilities$vocabulary_provider, pattern = relevant[[1L]]),
      guidance_boundary = "Current review status is authoritative; explain choices without approving scope or concepts. Technical checks do not establish clinical validity."
    ))
    repeat {
      value <- readline_with_navigation(message)
      if (is_back_signal(value)) stop(structure(list(message = "back", value = value), class = c("circe_back", "error", "condition")))
      value <- trimws(as.character(value %||% ""))
      if (!identical(tolower(value), "/capabilities")) return(value)
      cat(as.character(jsonlite::toJSON(capabilities, pretty = TRUE, auto_unbox = TRUE)), "\n")
    }
  }
  integer_answer <- function(message, minimum, maximum) {
    repeat {
      value <- ask(message)
      number <- suppressWarnings(as.integer(value))
      if (grepl("^-?[0-9]+$", value) && !is.na(number) && number >= minimum && number <= maximum) return(number)
      cat(sprintf("Enter an integer from %s through %s, or /back.\n", minimum, maximum))
    }
  }
  save_state <- function(state) .studyAgentSlashCirceSaveCheckpoint(root, state)
  tryCatch({
    state <- .studyAgentSlashCirceLoadCheckpoint(root)
    if (!is.null(state)) {
      choice <- tolower(ask(sprintf("Saved Circe review at stage %s. Type 'resume', 'new', or /back: ", state$stage)))
      if (identical(choice, "new")) state <- NULL
      else if (!identical(choice, "resume")) return(list(action = "retry"))
    }
    if (is.null(state)) {
      set_dialogue_context(paste0(tolower(role_label), "_selection"), role_label, context = list(
        review_step = "circe_scope", guidance_boundary = "Explain choices; do not decide scope or concepts for the user."))
      cat("\nBounded Circe authoring: Drug entry, overlapping-drug lookback, Condition evidence, and minimum age.\n")
      narrative <- trimws(as.character(role_statement %||% ""))
      label <- ask(sprintf("Clinical cohort label [%s]: ", narrative))
      if (!nzchar(label)) label <- narrative
      if (.studyAgentSlashIsGenericCohortLabel(label)) stop("A non-generic clinical cohort label is required.")
      if (!nzchar(narrative)) narrative <- label
      drug <- ask("Drug concept search term: ")
      condition <- ask("Supporting Condition concept search term: ")
      if (!nzchar(drug) || !nzchar(condition) || identical(drug, condition)) stop("Distinct Drug and Condition terms are required.")
      age <- integer_answer("Minimum age in years (event year minus birth year): ", 0L, 120L)
      prior <- integer_answer("Prior continuous observation in days: ", 1L, 36500L)
      washout <- integer_answer("Drug-free overlap lookback in days: ", 1L, 36500L)
      start <- integer_answer("Condition window start in days relative to index (0 or negative): ", -36500L, 0L)
      end <- integer_answer("Condition window end in days relative to index (0 or negative): ", -36500L, 0L)
      exit <- integer_answer("Fixed exit offset in days after index start: ", 0L, 36500L)
      era <- integer_answer("Cohort era padding in days: ", 0L, 36500L)
      limit <- integer_answer("Maximum candidate concepts per lane (1 to 500): ", 1L, 500L)
      if (prior < washout || start > end) stop("Observation must cover the lookback and the Condition window start must not exceed its end.")
      cat("\nThis pattern uses the first qualifying drug event, excludes prior drug records overlapping the lookback,\n",
          "qualifies entry using the Condition window, and searches without vocabulary restrictions.\n",
          "Age is event year minus year of birth, not exact birthday age.\n", sep = "")
      scope <- list(narrative = narrative, pattern = "drug_condition_age_overlap_v1", drug_term = drug, condition_term = condition,
                    drug_vocabulary_ids = list(), condition_vocabulary_ids = list(), event_order = "first_qualifying",
                    age_gte_years = age, age_basis = "event_year_minus_birth_year", prior_observation_days = prior,
                    drug_free_days = washout, drug_free_rule = "overlaps", condition_start_days = start,
                    condition_end_days = end, condition_placement = "entry_qualification", exit_offset_days = exit, era_pad_days = era)
      requirements <- .studyAgentSlashCirceRequirements(scope)
      cat(as.character(jsonlite::toJSON(list(label = label, scope = scope, requirements = requirements), pretty = TRUE, auto_unbox = TRUE)), "\n")
      if (!identical(tolower(ask("Does this capture every requirement in the cohort statement? Type 'complete' or /back: ")), "complete")) {
        cat("Scope is incomplete; no scope decision or concept search was made.\n"); return(list(action = "retry"))
      }
      scope$narrative_review <- "complete"
      assessed <- call_flow("assess_scope", scope = scope, requirements = requirements)
      if (!identical(assessed$status, "scope_review_required")) stop("ACP could not assess the proposed scope.")
      if (!identical(tolower(ask("Type 'approve scope' to confirm every displayed decision and requirement: ")), "approve scope")) {
        cat("Scope was not approved.\n"); return(list(action = "retry"))
      }
      approval <- list(decision = "scope", scope_digest = assessed$scope_digest, explicitly_approved = TRUE)
      state <- list(schema_version = "circe-shell-1", stage = "scope_approved", role_label = role_label,
                    label = label, scope = scope, requirements = requirements, scope_approval = approval,
                    candidate_limit = limit)
      save_state(state)
    }
    if (identical(state$stage, "scope_approved")) {
      found <- call_flow("retrieve", scope = state$scope, requirements = state$requirements,
                         scope_approval = state$scope_approval, candidate_limit = state$candidate_limit)
      if (!identical(found$status, "needs_concept_review")) stop(sprintf("Candidate retrieval did not complete (%s).", found$error %||% found$status %||% "unknown"))
      frame <- .studyAgentSlashCirceCandidateFrame(found$lanes)
      csv_path <- tempfile("candidate-review-", tmpdir = root, fileext = ".csv")
      utils::write.csv(frame, csv_path, row.names = FALSE, na = "")
      state$stage <- "candidate_review"; state$candidate_response <- found
      state$candidate_csv <- normalizePath(csv_path, winslash = "/", mustWork = TRUE)
      save_state(state)
      for (lane in found$lanes) cat(sprintf("%s: %s returned, matched=%s, truncated=%s, requested limit=%s, provider limit=%s.\n", lane$domain, lane$returned_count, lane$matched_count %||% "unknown", lane$truncated %||% "unknown", lane$candidate_limit %||% "unknown", lane$provider_reported_limit %||% "unknown"))
      cat("A retrieval limit is not evidence of concept-set completeness.\n")
    }
    if (identical(state$stage, "candidate_review")) {
      set_dialogue_context(paste0(tolower(role_label), "_selection"), role_label, context = list(
        review_step = "circe_candidate_review", confirmed_scope = state$scope,
        candidate_lanes = lapply(state$candidate_response$lanes, function(lane) list(domain = lane$domain,
          returned_count = lane$returned_count, matched_count = lane$matched_count, truncated = lane$truncated)),
        guidance_boundary = "Candidates are bounded and not approved; explain review without choosing policies."))
      cat(sprintf("\nReview candidates in %s. For each selected row enter yes in selected and explicit yes/no in excluded, descendants, and mapped.\n", state$candidate_csv))
      if (!identical(tolower(ask("Type 'reviewed' after saving the CSV, or /back to resume later: ")), "reviewed")) return(list(action = "retry"))
      csv_size <- file.info(state$candidate_csv)$size
      if (is.na(csv_size) || csv_size < 1L || csv_size > 5000000L) stop("Candidate review CSV is missing or too large.")
      reviewed_csv <- readBin(state$candidate_csv, what = "raw", n = csv_size)
      policies <- .studyAgentSlashCirceReadPolicies(state$candidate_csv, state$candidate_response$lanes)
      if (!identical(reviewed_csv, readBin(state$candidate_csv, what = "raw", n = csv_size + 1L))) stop("Candidate CSV changed during review; review it again.")
      policy_review <- call_flow("assess_policy", scope = state$scope, requirements = state$requirements,
                                 scope_approval = state$scope_approval, concept_policies = policies)
      if (!identical(policy_review$status, "policy_review_required") || !identical(policy_review$concept_policies, policies) ||
          !identical(policy_review$scope_digest, state$scope_approval$scope_digest)) stop("ACP policy assessment failed.")
      cat(as.character(jsonlite::toJSON(policies, pretty = TRUE, auto_unbox = TRUE)), "\n")
      if (!identical(tolower(ask("Type 'approve policies' to accept these exact concept policies: ")), "approve policies")) return(list(action = "retry"))
      if (!identical(reviewed_csv, readBin(state$candidate_csv, what = "raw", n = csv_size + 1L))) stop("Candidate CSV changed before approval; review it again.")
      state$stage <- "policy_approved"; state$policies <- policies
      state$policy_approval <- list(decision = "concept_policies", scope_digest = policy_review$scope_digest,
                                    concept_policies_digest = policy_review$policy_digest, explicitly_approved = TRUE)
      state$approved_candidate_csv_base64 <- jsonlite::base64_enc(reviewed_csv)
      save_state(state)
    }
    if (identical(state$stage, "policy_approved")) {
      cat("Resuming the saved policy decision; later CSV edits do not alter the approved policies. Start a new review to revise them.\n")
      policies <- state$policies
      policy_review <- call_flow("assess_policy", scope = state$scope, requirements = state$requirements,
                                 scope_approval = state$scope_approval, concept_policies = policies)
      if (!identical(policy_review$status, "policy_review_required") ||
          !identical(policy_review$scope_digest, state$policy_approval$scope_digest) ||
          !identical(policy_review$policy_digest, state$policy_approval$concept_policies_digest)) stop("Saved policy approval is stale; no draft was constructed.")
      draft <- call_flow("draft", scope = state$scope, concept_policies = policies, requirements = state$requirements,
                         scope_approval = state$scope_approval, policy_approval = state$policy_approval)
      if (!identical(draft$status, "draft") || !identical(draft$concept_policies, policies)) stop("ACP draft or policy integrity check failed.")
      snapshot <- list(contract_version = "circe-review-1", canonicalization_version = "study-agent-json-1",
                       scope = state$scope, requirements = state$requirements, concept_policies = policies, circe_expression = draft$circe_expression)
      assessed <- call_flow("assess_review", snapshot = snapshot, attestations = list(state$scope_approval))
      if (!identical(assessed$snapshot_digests$scope, state$scope_approval$scope_digest) || !identical(assessed$policy_comparison$status, "matched")) stop("ACP snapshot or policy comparison changed.")
      if (!identical(assessed$snapshot_digests$concept_policies, state$policy_approval$concept_policies_digest)) stop("Policy digest changed.")
      state$stage <- "technical_review"; state$snapshot <- snapshot; state$attestations <- list(state$scope_approval, state$policy_approval)
      save_state(state)
    }
    if (identical(state$stage, "technical_review")) {
      set_dialogue_context(paste0(tolower(role_label), "_selection"), role_label, context = list(
        review_step = "circe_technical_review", confirmed_scope = state$scope,
        guidance_boundary = "Technical checks do not establish clinical or database validity."))
      checked <- call_flow("check", snapshot = state$snapshot, attestations = state$attestations)
      state$last_technical_check <- checked
      technical_checkpoint <- save_state(state)
      if (!identical(checked$technical_validation, "passed") || !identical(checked$coverage$status, "complete")) {
        cat(sprintf("ACP technical checks are incomplete; no expression was approved (%s).\n", checked$error %||% "review coverage or compatibility"))
        return(list(action = "retry"))
      }
      preview_dir <- dirname(technical_checkpoint)
      preview_path <- file.path(preview_dir, "draft-circe.json")
      jsonlite::write_json(state$snapshot$circe_expression, preview_path, pretty = TRUE, auto_unbox = TRUE, digits = 22)
      jsonlite::write_json(checked, file.path(preview_dir, "technical-check-preview.json"), pretty = TRUE, auto_unbox = TRUE, digits = 22, null = "null")
      cat(sprintf("\nExact draft and technical evidence are saved in %s.\n", preview_dir))
      cat(.studyAgentSlashCirceExplainScope(state$scope), "\n")
      cat("\nExact Circe expression for review:\n")
      cat(as.character(jsonlite::toJSON(state$snapshot$circe_expression, pretty = TRUE, auto_unbox = TRUE)), "\n")
      cat(sprintf("Technical checks passed; SQL was generated but not executed. Capr: %s. Clinical review is not assessed.\n", checked$capr$status))
      if (identical(checked$capr$status, "capr_unavailable")) cat(sprintf("Strict Capr conversion is unavailable: %s. Capr-dependent steps remain blocked.\n", checked$capr$message %||% "unsupported"))
      if (!identical(tolower(ask("Type 'approve expression' to confirm this exact expression and policies: ")), "approve expression")) return(list(action = "retry"))
      digests <- checked$snapshot_digests
      expression_approval <- list(decision = "expression", scope_digest = digests$scope, concept_policies_digest = digests$concept_policies,
                                  circe_expression_digest = digests$circe_expression, technical_check_digest = checked$technical_check_digest,
                                  explicitly_approved = TRUE)
      state$attestations <- c(state$attestations, list(expression_approval))
      state$stage <- "expression_attested"
      save_state(state)
    }
    if (identical(state$stage, "expression_attested")) {
      approved <- call_flow("approve", snapshot = state$snapshot, attestations = state$attestations)
      if (!identical(approved$status, "approved")) {
        if (identical(approved$reason, "technical_check_attestation_stale")) {
          cat("Technical evidence changed. The prior expression decision is retained; review the expression again.\n")
          state$prior_expression_attestations <- c(state$prior_expression_attestations %||% list(), list(utils::tail(state$attestations, 1L)[[1L]]))
          state$attestations <- state$attestations[seq_len(2L)]; state$stage <- "technical_review"
          save_state(state)
          return(list(action = "retry"))
        }
        stop("ACP did not approve the exact reviewed snapshot; the saved decision is preserved.")
      }
      if (!identical(approved$circe_expression, state$snapshot$circe_expression) ||
          !identical(approved$concept_policies, state$snapshot$concept_policies)) stop("ACP returned a different reviewed snapshot.")
      state$stage <- "approved"; state$approved <- approved
      checkpoint <- save_state(state)
      attr(state, "checkpoint_path") <- checkpoint
    }
    if (!identical(state$stage, "approved")) stop("Unsupported Circe review checkpoint stage.")
    fresh <- call_flow("approve", snapshot = state$snapshot, attestations = state$attestations)
    if (!identical(fresh$status, "approved") || !identical(fresh$circe_expression, state$approved$circe_expression) ||
        !identical(fresh$concept_policies, state$approved$concept_policies) ||
        !identical(fresh$snapshot_digests, state$approved$snapshot_digests)) stop("Saved approval could not be revalidated; no artifact was imported.")
    if (is.null(state$clinical_review) || identical(state$clinical_review$status, "not_assessed")) {
      cat("Clinical review is separate from the technical checks; neither option proves clinical or database validity.\n")
      choice <- tolower(ask("Type 'reviewed' to record your clinical review, 'defer' to leave it unassessed, or /back: "))
      if (!choice %in% c("reviewed", "defer")) return(list(action = "retry"))
      expression_digest <- state$approved$snapshot_digests$circe_expression %||% ""
      if (!is.character(expression_digest) || length(expression_digest) != 1L || !grepl("^[0-9a-f]{64}$", expression_digest)) stop("Approved expression digest is unavailable; clinical review cannot be recorded.")
      state$clinical_review <- list(status = if (identical(choice, "reviewed")) "user_attested" else "not_assessed",
                                    expression_digest = expression_digest,
                                    statement = "User-supplied status; identity and clinical validity are not verified.")
      checkpoint <- save_state(state)
      attr(state, "checkpoint_path") <- checkpoint
    }
    checkpoint_dir <- dirname(attr(state, "checkpoint_path"))
    circe_path <- file.path(checkpoint_dir, "approved-circe.json")
    if (!file.exists(circe_path)) {
      jsonlite::write_json(state$approved$circe_expression, circe_path, pretty = TRUE, auto_unbox = TRUE, digits = 22)
    } else if (!identical(jsonlite::read_json(circe_path, simplifyVector = FALSE), state$approved$circe_expression)) {
      stop("Saved approved Circe differs from the approved checkpoint; no artifact was replaced.")
    }
    write_json_once <- function(value, filename) {
      path <- file.path(checkpoint_dir, filename)
      if (!file.exists(path)) jsonlite::write_json(value, path, pretty = TRUE, auto_unbox = TRUE, digits = 22, null = "null")
      else if (!identical(jsonlite::read_json(path, simplifyVector = FALSE), value)) stop(sprintf("Saved %s differs from the approved checkpoint.", filename))
    }
    write_json_once(state$approved$concept_policies, "approved-concept-policies.json")
    write_json_once(state$approved$requirements, "reviewed-requirements.json")
    write_json_once(state$approved$technical_check, "technical-check.json")
    write_json_once(state$approved$attestations, "attestations.json")
    write_json_once(state$clinical_review, "clinical-review.json")
    csv_copy <- file.path(checkpoint_dir, "approved-candidate-review.csv")
    csv_bytes <- jsonlite::base64_dec(state$approved_candidate_csv_base64)
    if (!file.exists(csv_copy)) writeBin(csv_bytes, csv_copy)
    else if (!identical(readBin(csv_copy, what = "raw", n = length(csv_bytes) + 1L), csv_bytes)) stop("Saved candidate review differs from the approved checkpoint.")
    capr_path <- file.path(checkpoint_dir, "strict-capr.R")
    if (identical(state$approved$technical_check$capr$status, "available") && nzchar(state$approved$technical_check$capr$code %||% "")) {
      code <- state$approved$technical_check$capr$code
      if (!file.exists(capr_path)) writeLines(code, capr_path, useBytes = TRUE)
      else if (!identical(paste(readLines(capr_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), code)) stop("Saved Capr artifact differs from the approved checkpoint.")
    } else {
      cat(sprintf("Strict Capr conversion is unavailable: %s. Capr-dependent steps remain blocked.\n", state$approved$technical_check$capr$message %||% "not available"))
    }
    cat(sprintf("Approved Circe and review state saved in %s. Clinical and database validity are not established.\n", checkpoint_dir))
    cohort <- state$approved$circe_expression
    .studyAgentSlashValidateCohortDefinitionJson(cohort, "approved Circe expression")
    id <- .studyAgentSlashStableImportedCohortId(.studyAgentSlashCanonicalCohortJson(cohort))
    imported <- .studyAgentSlashImportAcpCohortDefinition(list(phenotype_id = as.character(id), phenotype_name = state$label,
      justification = "Explicitly reviewed Circe-first cohort; clinical review not assessed.", circe_json = cohort), imported_definition_dir)
    imported$metadata$source_type <- "phenotype_make_computable"
    imported$metadata$artifact_dir <- root
    imported$metadata$validation <- state$approved$technical_check
    imported$metadata$clinical_review <- state$clinical_review
    list(action = "handled", imported = list(imported), selected_source_ids = imported$source_id,
         selected_ids = imported$cohort_definition_id, records = list(imported$metadata))
  }, circe_back = function(e) e$value)
}
