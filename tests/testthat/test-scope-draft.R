run_supporting_condition_scope_draft <- function(bounds_answers,
                                                 is_back_signal = function(value) FALSE) {
  artifact_root <- tempfile("scope-draft-supporting-condition-")
  dir.create(artifact_root, recursive = TRUE)
  answers <- c("", "y", "y", rep("", 9L), bounds_answers, "")
  prompts <- character()
  calls <- 0L
  local_mocked_bindings(
    .studyAgentSlashAcpPhenotypeMakeComputable = function(...) {
      calls <<- calls + 1L
      if (calls == 1L) {
        return(list(scope_draft = list(
          status = "supported", pattern = "drug_with_supporting_condition",
          index_event = "esketamine", domain = "Drug", entry_limit = "First",
          prior_observation_days = 0L, exit_strategy = "observation",
          supporting_condition_term = "major depressive disorder",
          supporting_condition_domain = "Condition",
          proposed_constraints = list(list(
            id = "index", text = "Esketamine is the index event.", kind = "index_event",
            parameters = list(term = "esketamine")
          )),
          rationale = "One treatment exposure with one indication condition.", warnings = list()
        )))
      }
      list(status = "needs_clarification")
    },
    .package = "slashOhdsiStrategusAssistant"
  )
  result <- .studyAgentSlashCreateComputableRoleSelectionFresh(
    role_label = "target",
    role_statement = "Patients with major depressive disorder initiating esketamine treatment.",
    client = slashOhdsiAcpClient::acp_client(check = FALSE),
    output_dir = artifact_root,
    imported_definition_dir = file.path(artifact_root, "imports"),
    readline_with_navigation = function(prompt) {
      prompts <<- c(prompts, prompt)
      if (grepl("Require no prior exposure", prompt, fixed = TRUE)) return("no")
      answer <- answers[[1L]]
      answers <<- answers[-1L]
      answer
    },
    is_back_signal = is_back_signal,
    write_json = function(value, target) jsonlite::write_json(value, target, auto_unbox = TRUE),
    offer_scope_draft = TRUE
  )
  list(result = result, prompts = prompts, artifact_root = artifact_root)
}

test_that("supporting-condition bounds accept Enter for the end-day default", {
  fixture <- run_supporting_condition_scope_draft(c("-180", ""))
  on.exit(unlink(fixture$artifact_root, recursive = TRUE, force = TRUE), add = TRUE)
  scope <- jsonlite::read_json(file.path(fixture$artifact_root, "phenotype-make-computable", "target", "confirmed-scope.json"), simplifyVector = FALSE)

  expect_identical(fixture$result$action, "retry")
  expect_identical(scope$supporting_condition_occurrence$start_days, -180L)
  expect_identical(scope$supporting_condition_occurrence$end_days, 0L)
})

test_that("supporting-condition start-day validation precedes the end-day prompt", {
  fixture <- run_supporting_condition_scope_draft(c("", "not-an-integer", "-30", ""))
  on.exit(unlink(fixture$artifact_root, recursive = TRUE, force = TRUE), add = TRUE)
  start_positions <- grep("Supporting-condition window start days relative to index", fixture$prompts)
  end_positions <- grep("Supporting-condition window end days relative to index", fixture$prompts)

  expect_identical(fixture$result$action, "retry")
  expect_length(start_positions, 3L)
  expect_length(end_positions, 1L)
  expect_lt(max(start_positions), min(end_positions))
})

test_that("supporting-condition end-day validation re-prompts invalid intervals", {
  inverted <- run_supporting_condition_scope_draft(c("-5", "-10", "-1"))
  on.exit(unlink(inverted$artifact_root, recursive = TRUE, force = TRUE), add = TRUE)
  positive <- run_supporting_condition_scope_draft(c("-5", "1", "0"))
  on.exit(unlink(positive$artifact_root, recursive = TRUE, force = TRUE), add = TRUE)
  inverted_scope <- jsonlite::read_json(file.path(inverted$artifact_root, "phenotype-make-computable", "target", "confirmed-scope.json"), simplifyVector = FALSE)
  positive_scope <- jsonlite::read_json(file.path(positive$artifact_root, "phenotype-make-computable", "target", "confirmed-scope.json"), simplifyVector = FALSE)

  expect_equal(sum(grepl("Supporting-condition window start days relative to index", inverted$prompts)), 1L)
  expect_equal(sum(grepl("Supporting-condition window end days relative to index", inverted$prompts)), 2L)
  expect_identical(inverted_scope$supporting_condition_occurrence$end_days, -1L)
  expect_equal(sum(grepl("Supporting-condition window start days relative to index", positive$prompts)), 1L)
  expect_equal(sum(grepl("Supporting-condition window end days relative to index", positive$prompts)), 2L)
  expect_identical(positive_scope$supporting_condition_occurrence$end_days, 0L)
})

test_that("supporting-condition bounds preserve /back", {
  fixture <- run_supporting_condition_scope_draft(
    "/back",
    is_back_signal = function(value) identical(value, "/back")
  )
  on.exit(unlink(fixture$artifact_root, recursive = TRUE, force = TRUE), add = TRUE)

  expect_identical(fixture$result, "/back")
  expect_equal(sum(grepl("Supporting-condition window end days relative to index", fixture$prompts)), 0L)
})

test_that("supported ACP scope draft becomes editable checklist defaults", {
  artifact_root <- tempfile("scope-draft-")
  dir.create(artifact_root, recursive = TRUE)
  on.exit(unlink(artifact_root, recursive = TRUE, force = TRUE), add = TRUE)
  answers <- c("", "y", "y", "", "", "", "", "", "", "", "no", "")
  prompts <- character()
  calls <- 0L
  local_mocked_bindings(
    .studyAgentSlashAcpPhenotypeMakeComputable = function(...) {
      calls <<- calls + 1L
      if (calls == 1L) {
        return(list(scope_draft = list(
          status = "supported", pattern = "single_direct_entry",
          index_event = "Cirrhosis", domain = "Condition", entry_limit = "First",
          prior_observation_days = 365L, exit_strategy = "observation",
          proposed_constraints = list(
            list(id = "index", text = "Cirrhosis is the index event.", kind = "index_event", parameters = list(term = "Cirrhosis")),
            list(id = "sequence", text = "Require cirrhosis after a specified drug exposure.", kind = "temporal_logic", parameters = list())
          ),
          rationale = "One direct condition event.", warnings = list()
        )))
      }
      list(status = "needs_clarification")
    },
    .package = "slashOhdsiStrategusAssistant"
  )
  result <- .studyAgentSlashCreateComputableRoleSelectionFresh(
    role_label = "target",
    role_statement = "Earliest cirrhosis with 365 days prior observation.",
    client = slashOhdsiAcpClient::acp_client(check = FALSE),
    output_dir = artifact_root,
    imported_definition_dir = file.path(artifact_root, "imports"),
    readline_with_navigation = function(prompt) {
      prompts <<- c(prompts, prompt)
      if (grepl("Require no prior exposure", prompt, fixed = TRUE)) return("no")
      answer <- answers[[1L]]
      answers <<- answers[-1L]
      answer
    },
    write_json = function(value, target) jsonlite::write_json(value, target, auto_unbox = TRUE),
    offer_scope_draft = TRUE,
    is_back_signal = function(value) identical(value, "/back")
  )
  expect_identical(result$action, "retry")
  expect_equal(calls, 2L)
  expect_true(any(grepl("Index event clinical term \\[Cirrhosis\\]", prompts)))
  expect_true(any(grepl("Index event OMOP domain \\[Condition\\]", prompts)))
  expect_true(any(grepl("Entry-event limit \\[First\\]", prompts)))
  expect_true(file.exists(file.path(artifact_root, "phenotype-make-computable", "target", "scope-draft-response.json")))
  handoff <- jsonlite::read_json(file.path(artifact_root, "phenotype-make-computable", "target", "scope-authoring-requirements.json"), simplifyVector = FALSE)
  expect_identical(handoff$approval, "pending")
  expect_identical(handoff$proposed_constraints[[2L]]$id, "sequence")
})

test_that("phenotype make-computable runtime forwards the reviewed requirements ledger", {
  captured <- list()
  local_mocked_bindings(
    acp_phenotype_make_computable = function(...) {
      captured[[length(captured) + 1L]] <<- list(...)
      list(status = "ok")
    },
    .package = "slashOhdsiAcpClient"
  )
  client <- slashOhdsiAcpClient::acp_client(check = FALSE)
  .studyAgentSlashAcpPhenotypeMakeComputable(
    client, "Oral baclofen", confirmed_scope = TRUE,
    scope = list(index_event = "baclofen"),
    reviewed_requirements = list(list(id = "route", text = "Require oral administration.", kind = "route"))
  )
  expect_identical(captured[[1L]]$reviewed_requirements[[1L]]$id, "route")
})

test_that("incidence outcome guidance preserves the statement and dialogue prompt", {
  root <- tempfile("incidence-outcome-guidance-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  statement <- "Pneumonia within 30 days after antibiotic initiation"
  calls <- list()
  guidance <- NULL
  statement_prompts <- 0L
  dialogue <- new_workflow_dialogue_session(
    study_intent_getter = function() "Pneumonia following antibiotic initiation",
    build_stage_context = function(studyIntent, dialogue_state) build_incidence_workflow_stage_context(studyIntent, dialogue_state),
    call_dialogue = function(stage_context, message) { guidance <<- stage_context; list(status = "ok") },
    render_response = function(response) invisible(NULL),
    input_provider = function(prompt) {
      if (grepl("Press Enter to build a computable phenotype", prompt, fixed = TRUE)) {
        statement_prompts <<- statement_prompts + 1L
        if (statement_prompts == 1L) return("/ohdsi Where does timing belong?")
      }
      ""
    }
  )
  local_mocked_bindings(
    .studyAgentSlashAcpPhenotypeMakeComputable = function(...) {
      calls[[length(calls) + 1L]] <<- list(...)
      list(status = "unavailable", error = "fixture")
    },
    .package = "slashOhdsiStrategusAssistant"
  )
  output <- capture.output(.studyAgentSlashCreateComputableRoleSelectionFresh(
    "outcome", statement, slashOhdsiAcpClient::acp_client(check = FALSE), root,
    file.path(root, "imports"), offer_scope_draft = TRUE, incidence_outcome_guidance = TRUE,
    readline_with_navigation = function(prompt) dialogue$readline(prompt, allow_back = TRUE),
    set_dialogue_context = dialogue$set_context
  ))
  expect_true(any(grepl("time-at-risk settings later determine", output, fixed = TRUE)))
  expect_true(any(grepl("own clinical or temporal criteria", output, fixed = TRUE)))
  expect_identical(calls[[1]]$narrative_statement, statement)
  expect_identical(statement_prompts, 2L)
  expect_identical(guidance$entities$active_role, "outcome")
  expect_match(guidance$legacy_context$outcome_timing_guidance, "own clinical or temporal criteria", fixed = TRUE)
  other_output <- capture.output(.studyAgentSlashCreateComputableRoleSelectionFresh(
    "outcome", statement, slashOhdsiAcpClient::acp_client(check = FALSE), root,
    file.path(root, "imports"), offer_scope_draft = TRUE,
    readline_with_navigation = function(prompt) ""
  ))
  expect_false(any(grepl("time-at-risk settings later determine", other_output, fixed = TRUE)))
})

test_that("reviewed concept disposition reaches concept review after scope preflight", {
  root <- tempfile("scope-disposition-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  requests <- list()
  review_prompt_count <- 0L
  choice_prompt_count <- 0L
  captured_context <- NULL
  methods_context <- NULL
  checklist_context <- NULL
  asked_checklist <- FALSE
  coverage_context <- NULL
  asked_coverage <- FALSE
  dialogue <- new_workflow_dialogue_session(
    study_intent_getter = function() "GI bleed after baclofen",
    build_stage_context = function(studyIntent, dialogue_state) build_incidence_workflow_stage_context(studyIntent, dialogue_state),
    call_dialogue = function(stage_context, message) {
      if (identical(message, "Does prior observation mean washout?")) {
        checklist_context <<- stage_context
        return(list(status = "ok"))
      }
      if (identical(message, "What happens after this review?")) {
        coverage_context <<- stage_context
        return(list(status = "ok"))
      }
      captured_context <<- stage_context
      methods_context <<- build_cohort_methods_workflow_stage_context("GI bleed after baclofen", dialogue$state)
      expect_identical(message, "How should I handle this requirement?")
      list(status = "ok")
    },
    render_response = function(response) invisible(NULL),
    input_provider = function(prompt) {
      if (grepl("Required prior continuous observation days", prompt, fixed = TRUE) && !asked_checklist) {
        asked_checklist <<- TRUE
        return("/ohdsi Does prior observation mean washout?")
      }
      if (grepl("Require no prior exposure", prompt, fixed = TRUE)) return("no")
      if (grepl("Confirm scope", prompt, fixed = TRUE)) return("CONFIRM")
      if (grepl("Type APPROVE to continue", prompt, fixed = TRUE)) {
        if (!asked_coverage) {
          asked_coverage <<- TRUE
          return("/ohdsi What happens after this review?")
        }
        review_prompt_count <<- review_prompt_count + 1L
        return(if (review_prompt_count <= 2L) "1" else "APPROVE")
      }
      if (grepl("Choice [1, 2, or 3]", prompt, fixed = TRUE)) {
        choice_prompt_count <<- choice_prompt_count + 1L
        return(if (choice_prompt_count == 1L) "/ohdsi How should I handle this requirement?" else if (choice_prompt_count == 2L) "1" else "2")
      }
      ""
    }
  )
  local_mocked_bindings(
    .studyAgentSlashAcpPhenotypeMakeComputable = function(...) {
      args <- list(...)
      requests[[length(requests) + 1L]] <<- args
      if (isTRUE(args$scope_draft)) return(list(scope_draft = list(
        status = "supported", index_event = "GI bleed", domain = "Condition",
        entry_limit = "All", prior_observation_days = 0L, exit_strategy = "observation",
        proposed_constraints = list(list(id = "site", text = "Upper or lower GI bleed", kind = "clinical_concept", disposition = "concept_review"))
      ), scope_dispositions = list(dispositions = list(
        scope_logic = list(consequence = "Check scope"),
        concept_review = list(consequence = "Review concepts"),
        needs_clarification = list(consequence = "Clarify first")
      )), scope_coverage_profile = list(profile = list(id = "guided_capr", version = 1L))))
      if (isTRUE(args$coverage_preflight)) return(list(status = "scope_coverage_ready", scope_coverage = list(complete = TRUE, results = list(list(id = "site", text = "Upper or lower GI bleed", status = "concept_review")))))
      if (isTRUE(args$confirmed_scope)) return(list(status = "needs_concept_review", review_id = "test", candidate_count = 0L))
      list(status = "needs_clarification")
    },
    .studyAgentSlashPmcReviewHandoff = function(..., reviewed_requirements) list(action = "retry", reviewed = reviewed_requirements),
    .package = "slashOhdsiStrategusAssistant"
  )
  result <- .studyAgentSlashCreateComputableRoleSelectionFresh(
    "outcome", "GI bleed", slashOhdsiAcpClient::acp_client(check = FALSE), root,
    file.path(root, "imports"), offer_scope_draft = TRUE,
    readline_with_navigation = function(prompt) dialogue$readline(prompt, allow_back = TRUE),
    set_dialogue_context = dialogue$set_context,
    write_json = function(value, path) jsonlite::write_json(value, path, auto_unbox = TRUE)
  )
  expect_identical(result$reviewed[[1]]$disposition, "concept_review")
  expect_identical(review_prompt_count, 3L)
  expect_identical(choice_prompt_count, 3L)
  expect_identical(checklist_context$legacy_context$review_step, "phenotype_scope_checklist")
  expect_identical(checklist_context$legacy_context$entered_scope_values$domain, "Condition")
  expect_match(coverage_context$legacy_context$concept_review_options, "CSV review", fixed = TRUE)
  expect_match(coverage_context$legacy_context$concept_review_options, "Atlas/ACP", fixed = TRUE)
  expect_identical(captured_context$current_step, "outcome_selection")
  expect_identical(captured_context$entities$active_role, "outcome")
  expect_identical(captured_context$legacy_context$selected_requirement$text, "Upper or lower GI bleed")
  expect_identical(captured_context$legacy_context$review_step, "phenotype_disposition_review")
  expect_true(length(captured_context$legacy_context$confirmed_scope) > 0L)
  expect_identical(methods_context$legacy_context$selected_requirement$text, "Upper or lower GI bleed")
  expect_true(any(vapply(requests, function(x) isTRUE(x$coverage_preflight), logical(1))))
  ledger <- jsonlite::read_json(file.path(root, "phenotype-make-computable", "outcome", "scope-authoring-requirements.json"), simplifyVector = FALSE)
  expect_identical(ledger$approval, "accepted_after_scope_confirmation")
  expect_identical(ledger$reviewed_requirements[[1]]$disposition, "concept_review")
})

test_that("one unresolved requirement does not label the whole scope unresolved", {
  root <- tempfile("scope-unresolved-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  local_mocked_bindings(
    .studyAgentSlashAcpPhenotypeMakeComputable = function(...) {
      args <- list(...)
      if (isTRUE(args$scope_draft)) return(list(scope_draft = list(
        status = "supported", index_event = "baclofen", domain = "Drug", entry_limit = "First",
        prior_observation_days = 0L, exit_strategy = "observation",
        proposed_constraints = list(
          list(id = "index", text = "Baclofen", kind = "index_event", disposition = "scope_logic", parameters = list(term = "baclofen")),
          list(id = "adult", text = "Adults", kind = "other", disposition = "needs_clarification", disposition_reason = "Confirm the minimum age.")
        )
      ), scope_dispositions = list(dispositions = list(scope_logic = list(), concept_review = list(), needs_clarification = list()))))
      if (isTRUE(args$coverage_preflight)) return(list(status = "needs_additional_authoring", scope_coverage = list(complete = FALSE, results = list(list(id = "index", status = "covered"), list(id = "adult", status = "needs_clarification")))))
      list(status = "needs_clarification")
    },
    .package = "slashOhdsiStrategusAssistant"
  )
  output <- capture.output(result <- .studyAgentSlashCreateComputableRoleSelectionFresh(
    "target", "Adults using baclofen", slashOhdsiAcpClient::acp_client(check = FALSE), root,
    file.path(root, "imports"), offer_scope_draft = TRUE,
    readline_with_navigation = function(prompt) if (grepl("Require no prior exposure", prompt, fixed = TRUE)) "no" else if (grepl("Confirm scope", prompt, fixed = TRUE)) "CONFIRM" else "",
    write_json = function(value, path) jsonlite::write_json(value, path, auto_unbox = TRUE)
  ))
  expect_identical(result$action, "retry")
  expect_true(any(grepl("1. Implemented in scope: Baclofen", output, fixed = TRUE)))
  expect_true(any(grepl("2. Needs your decision: Adults", output, fixed = TRUE)))
  expect_true(any(grepl("Confirm the minimum age", output, fixed = TRUE)))
  expect_false(any(grepl("1. Needs your decision", output, fixed = TRUE)))
})

test_that("a user can reject a mistaken proposed requirement and preserve the decision", {
  root <- tempfile("scope-not-required-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  actions <- c("1", "4", "NOT REQUIRED", "APPROVE")
  requests <- list()
  local_mocked_bindings(
    .studyAgentSlashAcpPhenotypeMakeComputable = function(...) {
      args <- list(...)
      requests[[length(requests) + 1L]] <<- args
      if (isTRUE(args$scope_draft)) return(list(scope_draft = list(
        status = "supported", index_event = "example condition", domain = "Condition",
        entry_limit = "All", prior_observation_days = 0L, exit_strategy = "observation",
        proposed_constraints = list(list(id = "choice", text = "First versus all?", kind = "entry_limit", disposition = "needs_clarification"))
      ), scope_dispositions = list(dispositions = list(scope_logic = list(), concept_review = list(), needs_clarification = list()))))
      if (isTRUE(args$coverage_preflight)) {
        if (identical(args$reviewed_requirements[[1]]$id, "choice")) return(list(status = "needs_additional_authoring", scope_coverage = list(complete = FALSE, results = list(list(id = "choice", status = "needs_clarification")))))
        return(list(status = "scope_coverage_ready", scope_coverage = list(complete = TRUE, results = list(list(id = "confirmed_index_event", status = "covered")))))
      }
      list(status = "needs_concept_review")
    },
    .studyAgentSlashPmcReviewHandoff = function(..., reviewed_requirements) list(action = "retry", reviewed = reviewed_requirements),
    .package = "slashOhdsiStrategusAssistant"
  )
  result <- .studyAgentSlashCreateComputableRoleSelectionFresh(
    "outcome", "example condition", slashOhdsiAcpClient::acp_client(check = FALSE), root,
    file.path(root, "imports"), offer_scope_draft = TRUE,
    readline_with_navigation = function(prompt) {
      if (grepl("Require no prior exposure", prompt, fixed = TRUE)) return("no")
      if (grepl("Confirm scope", prompt, fixed = TRUE)) return("CONFIRM")
      if (grepl("Type APPROVE to continue", prompt, fixed = TRUE) || grepl("Choice [1, 2, or 3]", prompt, fixed = TRUE) || grepl("Type NOT REQUIRED", prompt, fixed = TRUE)) {
        value <- actions[[1L]]
        actions <<- actions[-1L]
        return(value)
      }
      ""
    },
    write_json = function(value, path) jsonlite::write_json(value, path, auto_unbox = TRUE)
  )
  ledger <- jsonlite::read_json(file.path(root, "phenotype-make-computable", "outcome", "scope-authoring-requirements.json"), simplifyVector = FALSE)
  expect_identical(ledger$excluded_proposals[[1]]$id, "choice")
  expect_identical(ledger$proposed_constraints[[1]]$id, "choice")
  expect_identical(ledger$reviewed_requirements[[1]]$id, "confirmed_index_event")
  expect_identical(ledger$approval, "accepted_after_scope_confirmation")
  expect_identical(result$reviewed[[1]]$id, "confirmed_index_event")
})

test_that("matching checklist decisions and clinical content need one coverage approval", {
  root <- tempfile("scope-reconciled-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  approval_count <- 0L
  local_mocked_bindings(
    .studyAgentSlashAcpPhenotypeMakeComputable = function(...) {
      args <- list(...)
      if (isTRUE(args$scope_draft)) return(list(scope_draft = list(
        status = "supported", index_event = "example event", domain = "Condition", entry_limit = "All",
        prior_observation_days = 0L, exit_strategy = "observation",
        proposed_constraints = list(
          list(id = "index", text = "Example event", kind = "index_event", parameters = list(term = "example event"), disposition = "needs_clarification"),
          list(id = "content", text = "Both specified clinical forms", kind = "clinical_concept", disposition = "concept_review")
        ), open_questions = list(list(id = "entry", field = "entry_limit", text = "First or all?"))
      ), scope_dispositions = list(dispositions = list(scope_logic = list(), concept_review = list(), needs_clarification = list()))))
      if (isTRUE(args$coverage_preflight)) return(list(status = "scope_coverage_ready", scope_coverage = list(complete = TRUE, results = list(
        list(id = "index", status = "covered", evidence = list(suggested_disposition = "scope_logic")),
        list(id = "content", status = "concept_review")
      ))))
      list(status = "needs_concept_review")
    },
    .studyAgentSlashPmcReviewHandoff = function(..., reviewed_requirements) list(action = "retry", reviewed = reviewed_requirements),
    .package = "slashOhdsiStrategusAssistant"
  )
  result <- .studyAgentSlashCreateComputableRoleSelectionFresh(
    "outcome", "example event including both clinical forms", slashOhdsiAcpClient::acp_client(check = FALSE), root,
    file.path(root, "imports"), offer_scope_draft = TRUE,
    readline_with_navigation = function(prompt) {
      if (grepl("Require no prior exposure", prompt, fixed = TRUE)) return("no")
      if (grepl("Confirm scope", prompt, fixed = TRUE)) return("CONFIRM")
      if (grepl("Type APPROVE to continue", prompt, fixed = TRUE)) { approval_count <<- approval_count + 1L; return("APPROVE") }
      ""
    }, write_json = function(value, path) jsonlite::write_json(value, path, auto_unbox = TRUE)
  )
  ledger <- jsonlite::read_json(file.path(root, "phenotype-make-computable", "outcome", "scope-authoring-requirements.json"), simplifyVector = FALSE)
  expect_identical(approval_count, 1L)
  expect_identical(ledger$proposed_constraints[[1]]$disposition, "needs_clarification")
  expect_identical(result$reviewed[[1]]$disposition, "scope_logic")
  expect_identical(result$reviewed[[2]]$disposition, "concept_review")
  expect_identical(ledger$confirmed_scope$entry_limit, "All")
  expect_identical(ledger$approval, "accepted_after_scope_confirmation")
})

test_that("a matching proposed index term reaches approval without dropping its requirement", {
  root <- tempfile("scope-index-disposition-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  approval_count <- 0L
  local_mocked_bindings(
    .studyAgentSlashAcpPhenotypeMakeComputable = function(...) {
      args <- list(...)
      if (isTRUE(args$scope_draft)) return(list(scope_draft = list(
        status = "supported", index_event = "example drug", domain = "Drug", entry_limit = "First",
        prior_observation_days = 0L, exit_strategy = "observation",
        proposed_constraints = list(list(id = "index", text = "Example drug exposure", kind = "index_event", parameters = list(term = "example drug"), disposition = "concept_review"))
      ), scope_dispositions = list(dispositions = list(scope_logic = list(), concept_review = list(), needs_clarification = list()))))
      if (isTRUE(args$coverage_preflight)) {
        expect_identical(args$reviewed_requirements[[1]]$disposition, "scope_logic")
        return(list(status = "scope_coverage_ready", scope_coverage = list(complete = TRUE, results = list(list(id = "index", status = "covered")))))
      }
      list(status = "needs_concept_review")
    },
    .studyAgentSlashPmcReviewHandoff = function(..., reviewed_requirements) list(action = "retry", reviewed = reviewed_requirements),
    .package = "slashOhdsiStrategusAssistant"
  )
  output <- capture.output(result <- .studyAgentSlashCreateComputableRoleSelectionFresh(
    "target", "example drug exposure", slashOhdsiAcpClient::acp_client(check = FALSE), root, file.path(root, "imports"),
    offer_scope_draft = TRUE, readline_with_navigation = function(prompt) {
      if (grepl("Require no prior exposure", prompt, fixed = TRUE)) return("no")
      if (grepl("Confirm scope", prompt, fixed = TRUE)) return("CONFIRM")
      if (grepl("Type APPROVE to continue", prompt, fixed = TRUE)) { approval_count <<- approval_count + 1L; return("APPROVE") }
      ""
    }, write_json = function(value, path) jsonlite::write_json(value, path, auto_unbox = TRUE)
  ))
  ledger <- jsonlite::read_json(file.path(root, "phenotype-make-computable", "target", "scope-authoring-requirements.json"), simplifyVector = FALSE)
  expect_identical(approval_count, 1L)
  expect_identical(ledger$proposed_constraints[[1]]$disposition, "concept_review")
  expect_identical(result$reviewed[[1]]$disposition, "scope_logic")
  expect_identical(result$reviewed[[1]]$text, "Example drug exposure")
  expect_true(any(grepl("Review the full text of each requirement", output, fixed = TRUE)))
  expect_length(ledger$excluded_proposals, 0L)
})

test_that("drug-free lookback is separately confirmed and retained in the scope", {
  root <- tempfile("drug-free-scope-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  lookback_context <- NULL
  local_mocked_bindings(
    .studyAgentSlashAcpPhenotypeMakeComputable = function(...) {
      args <- list(...)
      if (isTRUE(args$scope_draft)) return(list(scope_draft = list(
        status = "supported", index_event = "example drug", domain = "Drug", entry_limit = "First",
        prior_observation_days = 180L, exit_strategy = "observation",
        open_questions = list(list(text = "Does first prescription require a drug-free lookback?")),
        proposed_constraints = list(list(id = "washout", text = "Example drug", kind = "index_event", parameters = list(term = "example drug"), disposition = "scope_logic"))
      ), scope_dispositions = list(dispositions = list(scope_logic = list(), concept_review = list(), needs_clarification = list()))))
      if (isTRUE(args$coverage_preflight)) return(list(status = "scope_coverage_ready", scope_coverage = list(complete = TRUE, results = list(
        list(id = "washout", status = "covered", evidence = list(suggested_disposition = "scope_logic"))))))
      list(status = "needs_concept_review")
    },
    .studyAgentSlashPmcReviewHandoff = function(..., reviewed_requirements) list(action = "retry", reviewed = reviewed_requirements),
    .package = "slashOhdsiStrategusAssistant"
  )
  result <- .studyAgentSlashCreateComputableRoleSelectionFresh(
    "target", "new users of example drug", slashOhdsiAcpClient::acp_client(check = FALSE), root, file.path(root, "imports"),
    offer_scope_draft = TRUE, readline_with_navigation = function(prompt) {
      if (grepl("Require no prior exposure", prompt, fixed = TRUE)) return("y")
      if (grepl("Drug-free lookback duration", prompt, fixed = TRUE)) return("365")
      if (grepl("Revised prior continuous observation days", prompt, fixed = TRUE)) return("365")
      if (grepl("Prior record rule", prompt, fixed = TRUE)) return("overlap")
      if (grepl("Confirm scope", prompt, fixed = TRUE)) return("CONFIRM")
      if (grepl("Type APPROVE to continue", prompt, fixed = TRUE)) return("APPROVE")
      ""
    }, set_dialogue_context = function(stage, role, context) {
      if (grepl("Prior record rule", context$active_prompt %||% "", fixed = TRUE)) lookback_context <<- context
    }, write_json = function(value, path) jsonlite::write_json(value, path, auto_unbox = TRUE)
  )
  scope <- jsonlite::read_json(file.path(root, "phenotype-make-computable", "target", "confirmed-scope.json"), simplifyVector = FALSE)
  expect_identical(scope$drug_free_lookback$days, 365L)
  expect_identical(scope$drug_free_lookback$event_rule, "overlaps")
  expect_identical(scope$drug_free_lookback$end_day, -1L)
  expect_identical(scope$prior_observation, 365L)
  expect_identical(lookback_context$entered_scope_values$days, 365L)
  expect_identical(lookback_context$entered_scope_values$lookback_choice, "y")
  expect_identical(result$reviewed[[1]]$disposition, "scope_logic")
})

test_that("a different proposed index term remains blocked and explains its choices", {
  root <- tempfile("scope-index-mismatch-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  review_actions <- c("APPROVE", "1", "")
  captured_context <- NULL
  local_mocked_bindings(
    .studyAgentSlashAcpPhenotypeMakeComputable = function(...) {
      args <- list(...)
      if (isTRUE(args$scope_draft)) return(list(scope_draft = list(
        status = "supported", index_event = "selected drug", domain = "Drug", entry_limit = "First",
        prior_observation_days = 0L, exit_strategy = "observation",
        proposed_constraints = list(list(id = "index", text = "Other drug", kind = "index_event", parameters = list(term = "other drug"), disposition = "concept_review"))
      ), scope_dispositions = list(dispositions = list(scope_logic = list(), concept_review = list(), needs_clarification = list()))))
      if (isTRUE(args$coverage_preflight)) {
        expect_identical(args$reviewed_requirements[[1]]$disposition, "concept_review")
        return(list(status = "needs_additional_authoring", scope_coverage = list(complete = FALSE, results = list(list(id = "index", status = "requires_additional_authoring")))))
      }
      list(status = "needs_clarification")
    }, .package = "slashOhdsiStrategusAssistant"
  )
  output <- capture.output(result <- .studyAgentSlashCreateComputableRoleSelectionFresh(
    "target", "other drug", slashOhdsiAcpClient::acp_client(check = FALSE), root, file.path(root, "imports"),
    offer_scope_draft = TRUE, readline_with_navigation = function(prompt) {
      if (grepl("Require no prior exposure", prompt, fixed = TRUE)) return("no")
      if (grepl("Confirm scope", prompt, fixed = TRUE)) return("CONFIRM")
      if (grepl("Choice [1, 2, or 3]", prompt, fixed = TRUE)) return("2")
      if (grepl("Type APPROVE to continue", prompt, fixed = TRUE)) { value <- review_actions[[1L]]; review_actions <<- review_actions[-1L]; return(value) }
      ""
    }, set_dialogue_context = function(stage, role, context) {
      if (identical(context$review_step, "phenotype_disposition_review")) captured_context <<- context
    }, write_json = function(value, path) jsonlite::write_json(value, path, auto_unbox = TRUE)
  ))
  expect_identical(result$action, "retry")
  expect_true(any(grepl("other drug' does not match the confirmed index term 'selected drug", output, fixed = TRUE)))
  expect_true(any(grepl("Concept selection is unavailable", output, fixed = TRUE)))
  expect_true(any(grepl("Resolve the outstanding items", output, fixed = TRUE)))
  expect_false(captured_context$concept_selection_available)
  expect_identical(captured_context$selected_coverage$status, "requires_additional_authoring")
})

test_that("an incomplete ACP coverage report cannot be approved", {
  root <- tempfile("scope-invalid-report-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  approval_prompted <- FALSE
  local_mocked_bindings(
    .studyAgentSlashAcpPhenotypeMakeComputable = function(...) {
      args <- list(...)
      if (isTRUE(args$scope_draft)) return(list(scope_draft = list(
        status = "supported", index_event = "event", domain = "Condition", entry_limit = "All",
        prior_observation_days = 0L, exit_strategy = "observation",
        proposed_constraints = list(list(id = "index", text = "event", kind = "index_event", parameters = list(term = "event")))
      ), scope_dispositions = list(dispositions = list(scope_logic = list(), concept_review = list(), needs_clarification = list()))))
      list(status = "scope_coverage_ready", scope_coverage = list(results = list(list(id = "index", status = "covered"))))
    }, .package = "slashOhdsiStrategusAssistant"
  )
  output <- capture.output(result <- .studyAgentSlashCreateComputableRoleSelectionFresh(
    "target", "event", slashOhdsiAcpClient::acp_client(check = FALSE), root, file.path(root, "imports"),
    offer_scope_draft = TRUE, readline_with_navigation = function(prompt) {
      if (grepl("Require no prior exposure", prompt, fixed = TRUE)) return("no")
      if (grepl("Confirm scope", prompt, fixed = TRUE)) return("CONFIRM")
      if (grepl("Type APPROVE", prompt, fixed = TRUE)) approval_prompted <<- TRUE
      ""
    }, write_json = function(value, path) jsonlite::write_json(value, path, auto_unbox = TRUE)
  ))
  expect_identical(result$action, "retry")
  expect_false(approval_prompted)
  expect_true(any(grepl("incomplete or mismatched coverage report", output, fixed = TRUE)))
})


test_that("unsupported ACP scope draft presents open scope work before the checklist", {
  artifact_root <- tempfile("scope-draft-none-")
  dir.create(artifact_root, recursive = TRUE)
  on.exit(unlink(artifact_root, recursive = TRUE, force = TRUE), add = TRUE)
  answers <- c("", "y", "/back")
  prompts <- character()
  local_mocked_bindings(
    .studyAgentSlashAcpPhenotypeMakeComputable = function(...) {
      list(scope_draft = list(
        status = "needs_clarification", rationale = "Temporal logic needs review.",
        proposed_constraints = list(list(id = "sequence", text = "Cirrhosis after drug exposure.", kind = "temporal_logic", parameters = list()))
      ))
    },
    .package = "slashOhdsiStrategusAssistant"
  )
  result <- .studyAgentSlashCreateComputableRoleSelectionFresh(
    role_label = "target", role_statement = "Cirrhosis after drug exposure.",
    client = slashOhdsiAcpClient::acp_client(check = FALSE), output_dir = artifact_root,
    imported_definition_dir = file.path(artifact_root, "imports"),
    readline_with_navigation = function(prompt) {
      prompts <<- c(prompts, prompt)
      if (grepl("Require no prior exposure", prompt, fixed = TRUE)) return("no")
      answer <- answers[[1L]]
      answers <<- answers[-1L]
      answer
    },
    write_json = function(value, target) jsonlite::write_json(value, target, auto_unbox = TRUE),
    offer_scope_draft = TRUE,
    is_back_signal = function(value) identical(value, "/back")
  )
  expect_identical(result, "/back")
  expect_true(any(grepl("Press Enter to continue", prompts, fixed = TRUE)))
  expect_false(file.exists(file.path(artifact_root, "phenotype-make-computable", "target", "confirmed-scope.json")))
})


test_that("drug-plus-condition scope draft requires a human evidence window", {
  artifact_root <- tempfile("scope-draft-drug-condition-")
  dir.create(artifact_root, recursive = TRUE)
  on.exit(unlink(artifact_root, recursive = TRUE, force = TRUE), add = TRUE)
  answers <- c(
    "", "y", "y", "", "", "", "", "", "", "", "", "",
    "", "", "-180", "", ""
  )
  prompts <- character()
  calls <- 0L
  local_mocked_bindings(
    .studyAgentSlashAcpPhenotypeMakeComputable = function(...) {
      calls <<- calls + 1L
      if (calls == 1L) {
        return(list(scope_draft = list(
          status = "supported", pattern = "drug_with_supporting_condition",
          index_event = "esketamine", domain = "Drug", entry_limit = "First",
          prior_observation_days = 0L, exit_strategy = "observation",
          supporting_condition_term = "major depressive disorder",
          supporting_condition_domain = "Condition",
          proposed_constraints = list(list(id = "index", text = "Esketamine is the index event.", kind = "index_event", parameters = list(term = "esketamine"))),
          rationale = "One treatment exposure with one indication condition.", warnings = list()
        )))
      }
      list(status = "needs_clarification")
    },
    .package = "slashOhdsiStrategusAssistant"
  )
  result <- .studyAgentSlashCreateComputableRoleSelectionFresh(
    role_label = "target", role_statement = "Patients with major depressive disorder initiating esketamine treatment.",
    client = slashOhdsiAcpClient::acp_client(check = FALSE), output_dir = artifact_root,
    imported_definition_dir = file.path(artifact_root, "imports"),
    readline_with_navigation = function(prompt) {
      prompts <<- c(prompts, prompt)
      if (grepl("Require no prior exposure", prompt, fixed = TRUE)) return("no")
      answer <- answers[[1L]]
      answers <<- answers[-1L]
      answer
    },
    write_json = function(value, target) jsonlite::write_json(value, target, auto_unbox = TRUE),
    offer_scope_draft = TRUE
  )
  expect_identical(result$action, "retry")
  expect_true(any(grepl("Require suggested supporting Condition occurrence \\[major depressive disorder\\]", prompts)))
  expect_equal(sum(grepl("Supporting-condition window start days relative to index", prompts)), 3L)
  scope <- jsonlite::read_json(file.path(artifact_root, "phenotype-make-computable", "target", "confirmed-scope.json"), simplifyVector = FALSE)
  expect_identical(scope$supporting_condition_occurrence$concept_set, "major depressive disorder")
  expect_identical(scope$supporting_condition_occurrence$start_days, -180L)
  expect_identical(scope$supporting_condition_occurrence$end_days, 0L)
})


test_that("condition-plus-Visit scope draft requires an explicit overlap mode", {
  artifact_root <- tempfile("scope-draft-condition-visit-")
  dir.create(artifact_root, recursive = TRUE)
  on.exit(unlink(artifact_root, recursive = TRUE, force = TRUE), add = TRUE)
  answers <- c("", "y", "y", "", "", "", "", "", "", "", "", "", "entry", "")
  prompts <- character()
  calls <- 0L
  local_mocked_bindings(
    .studyAgentSlashAcpPhenotypeMakeComputable = function(...) {
      calls <<- calls + 1L
      if (calls == 1L) {
        return(list(scope_draft = list(
          status = "supported", pattern = "condition_with_visit_restriction",
          index_event = "acute cystitis", domain = "Condition", entry_limit = "First",
          prior_observation_days = 0L, exit_strategy = "observation",
          visit_term = "emergency room or inpatient visit", visit_domain = "Visit",
          proposed_constraints = list(list(id = "index", text = "Acute cystitis is the index event.", kind = "index_event", parameters = list(term = "acute cystitis"))),
          rationale = "One Condition event with one Visit restriction.", warnings = list()
        )))
      }
      list(status = "needs_clarification")
    },
    .package = "slashOhdsiStrategusAssistant"
  )
  result <- .studyAgentSlashCreateComputableRoleSelectionFresh(
    role_label = "target", role_statement = "Acute cystitis with an emergency room or inpatient visit restriction.",
    client = slashOhdsiAcpClient::acp_client(check = FALSE), output_dir = artifact_root,
    imported_definition_dir = file.path(artifact_root, "imports"),
    readline_with_navigation = function(prompt) {
      prompts <<- c(prompts, prompt)
      if (grepl("Require no prior exposure", prompt, fixed = TRUE)) return("no")
      answer <- answers[[1L]]
      answers <<- answers[-1L]
      answer
    },
    write_json = function(value, target) jsonlite::write_json(value, target, auto_unbox = TRUE),
    offer_scope_draft = TRUE
  )
  expect_identical(result$action, "retry")
  expect_true(any(grepl("Require suggested Visit restriction \\[emergency room or inpatient visit\\]", prompts)))
  expect_true(any(grepl("Visit overlap mode \\[entry or attrition\\]", prompts)))
  scope <- jsonlite::read_json(file.path(artifact_root, "phenotype-make-computable", "target", "confirmed-scope.json"), simplifyVector = FALSE)
  expect_identical(scope$criterion_domains[["emergency room or inpatient visit"]], "Visit")
  expect_true(scope$visit_overlap)
  expect_identical(scope$visit_overlap_mode, "entry")
})


test_that("confirmed lookback explanation states overlap bounds and distinguishes starts", {
  scope <- list(drug_free_lookback = list(concept_set = "Baclofen", days = 365L, end_day = -1L, event_rule = "overlaps"))
  overlap <- .studyAgentSlashPmcScopeExplanation(scope)
  expect_match(overlap, "starts on or before day -1 and ends on or after day -365", fixed = TRUE)
  expect_match(overlap, "separate from prior continuous observation", fixed = TRUE)
  expect_match(overlap, "Records outside the observation period can count", fixed = TRUE)
  scope$drug_free_lookback$event_rule <- "starts"
  starts <- .studyAgentSlashPmcScopeExplanation(scope)
  expect_match(starts, "starts on any day from -365 through -1", fixed = TRUE)
  expect_false(grepl("ends on or after", starts, fixed = TRUE))
  expect_identical(.studyAgentSlashPmcScopeExplanation(list()), "")
})
