options(studyAgent.promptLayout = "terminal")
testthat::test_that("scripted dialogue input preserves back navigation", {
  transcript <- new_shell_transcript(c("/back", "answer"))
  session <- new_workflow_dialogue_session(
    interactive = TRUE,
    input_provider = transcript$readline,
    study_intent_getter = function() "test study",
    build_stage_context = function(studyIntent, dialogue_state) list(),
    call_dialogue = function(stage_context, message) list(status = "ok")
  )
  back <- session$readline("Choose: ", allow_back = TRUE)
  testthat::expect_true(inherits(back, "workflow_navigation_signal"))
  testthat::expect_identical(back$action, "back")
  testthat::expect_identical(session$readline("Next: "), "answer")
  testthat::expect_true(transcript$expect_complete())
})


testthat::test_that("slash guidance and deferred back re-prompt an atomic wizard field", {
  transcript <- new_shell_transcript(c("/ohdsi why does this setting matter?", "/back", "42"))
  dialogue_calls <- list()
  session <- new_workflow_dialogue_session(
    interactive = TRUE,
    input_provider = transcript$readline,
    study_intent_getter = function() "test study",
    build_stage_context = function(studyIntent, dialogue_state) list(step = "atomic_wizard"),
    call_dialogue = function(stage_context, message) {
      dialogue_calls[[length(dialogue_calls) + 1L]] <<- list(context = stage_context, message = message)
      list(status = "ok", dialogue = list(answer = "Use a clinically justified value."))
    }
  )
  value <- session$readline(
    "Setting: ", allow_back = TRUE,
    deferred_back_message = "Finish this section before using /back at its next stage boundary."
  )
  testthat::expect_identical(value, "42")
  testthat::expect_length(dialogue_calls, 1L)
  testthat::expect_identical(dialogue_calls[[1]]$message, "why does this setting matter?")
  testthat::expect_length(transcript$prompts(), 3L)
  testthat::expect_true(transcript$expect_complete())
})
testthat::test_that("workflow prompts use fixed-width visual framing", {
  previous <- options(studyAgent.promptWidth = 32L, studyAgent.promptLayout = "rstudio")
  on.exit(options(previous), add = TRUE)

  wrapped <- wrap_workflow_dialogue_prompt(
    "Source for target cohort [ai=agentic search (default), create=new definition, pl=Phenotype Library, file=JSON file, dir=directory, db=database cohort]: "
  )
  lines <- strsplit(wrapped, "\n", fixed = TRUE)[[1]]
  testthat::expect_gt(length(lines), 2L)
  testthat::expect_true(all(nchar(lines, type = "width") == 32L))
  testthat::expect_true(all(endsWith(lines, "|")))
  testthat::expect_identical(wrap_workflow_dialogue_prompt("Continue: "), "Continue                       |")
  testthat::expect_identical(.studyAgentSlashWorkflowDialogueResponsePrompt(), "                      Response |")
})


testthat::test_that("long source prompts retain the entered response", {
  prompts <- character()
  framed <- utils::capture.output(
    value <- .studyAgentSlashWorkflowDialogueReadInput(
      input_provider = function(prompt) {
        prompts <<- c(prompts, prompt)
        "resume"
      },
      prompt = "Source for target cohort [ai=agentic search (default), create=new definition, resume=resume saved review, pl=Phenotype Library, file=JSON file, dir=directory, db=database cohort]: ",
      console_input = TRUE
    )
  )

  testthat::expect_identical(value, "resume")
  testthat::expect_length(prompts, 1L)
  testthat::expect_true(endsWith(prompts[[1L]], "Response |"))
  testthat::expect_identical(nchar(prompts[[1L]], type = "width"), workflow_dialogue_prompt_width())
  testthat::expect_true(all(endsWith(framed, "|")))
})

testthat::test_that("blank yes/no responses visibly confirm the accepted default", {
  accepted_yes <- utils::capture.output(value_yes <- .studyAgentSlashAnnounceAcceptedDefault(TRUE))
  accepted_no <- utils::capture.output(value_no <- .studyAgentSlashAnnounceAcceptedDefault(FALSE))

  testthat::expect_true(value_yes)
  testthat::expect_false(value_no)
  testthat::expect_identical(accepted_yes, "Accepted default: Yes.")
  testthat::expect_identical(accepted_no, "Accepted default: No.")
})


testthat::test_that("incidence shell uses its ACP client abstraction for intent splitting", {
  shell_source <- paste(deparse(body(runStrategusIncidenceShell)), collapse = "\n")
  testthat::expect_false(grepl("acp_connect\\(", shell_source))
  testthat::expect_match(shell_source, "create_acp_client", fixed = TRUE)
})

testthat::test_that("terminal layout is honored at the first prompt in both shells", {
  previous <- options(studyAgent.promptLayout = "terminal")
  on.exit(options(previous), add = TRUE)

  shell_cases <- list(
    incidence = runStrategusIncidenceShell,
    cohort_methods = runStrategusCohortMethodsShell
  )
  for (shell in shell_cases) {
    prompts <- character()
    result <- shell(
      outputDir = tempfile("terminal-first-prompt-"),
      interactive = TRUE,
      showBanner = FALSE,
      checkRuntime = FALSE,
      aiSupport = "disabled",
      inputProvider = function(prompt) {
        prompts <<- c(prompts, prompt)
        "/quit"
      }
    )
    testthat::expect_identical(result$status, "quit")
    testthat::expect_match(prompts[[1L]], "Write a sentence", perl = TRUE)
    testthat::expect_true(endsWith(prompts[[1L]], "|"))
  }
})


testthat::test_that("slash quit returns either workflow shell to R", {
  input_provider <- function(prompt) "/quit"
  incidence <- runStrategusIncidenceShell(
    outputDir = tempfile("incidence-quit-"), interactive = TRUE, showBanner = FALSE,
    checkRuntime = FALSE, aiSupport = "disabled", inputProvider = input_provider
  )
  cohort_methods <- runStrategusCohortMethodsShell(
    outputDir = tempfile("cohort-methods-quit-"), interactive = TRUE, showBanner = FALSE,
    checkRuntime = FALSE, aiSupport = "disabled", inputProvider = input_provider
  )
  testthat::expect_identical(incidence$status, "quit")
  testthat::expect_identical(cohort_methods$status, "quit")
})


testthat::test_that("fixed-width renderer removes Markdown table delimiters", {
  markdown <- paste(
    "### Concept set",
    "|Concept ID|Concept Name|Vocabulary|",
    "|:---|:---|:---|",
    "|1|A long concept name intended to be clipped in a console column|SNOMED|",
    sep = "\n"
  )
  rendered <- .studyAgentSlashCirceDefinitionConsole(markdown, max_column_width = 24L)
  testthat::expect_false(grepl("|", rendered, fixed = TRUE))
  testthat::expect_match(rendered, "Concept ID", fixed = TRUE)
  testthat::expect_match(rendered, "...", fixed = TRUE)
})

testthat::test_that("empty CohortMethod recommendations return to the source menu", {
  transcript <- new_shell_transcript(c(
    "", "ACE inhibitor", "Statins", "Heart failure", "", "", "", "ai"
  ))
  fixture <- function(flow_name, body, url) {
    if (identical(flow_name, "phenotype_recommendation")) {
      return(list(
        recommendations = list(phenotype_recommendations = list()),
        fallback_reason = "no_direct_role_match"
      ))
    }
    stop(sprintf("Unexpected fixture flow: %s", flow_name))
  }

  testthat::expect_error(
    runStrategusCohortMethodsShell(
      outputDir = tempfile("shell-transcript-"),
      interactive = TRUE,
      showBanner = FALSE,
      checkRuntime = FALSE,
      aiSupport = "enabled",
      inputProvider = transcript$readline,
      acpFlowCaller = fixture
    ),
    "Shell transcript exhausted at prompt: Source for target cohort"
  )
  testthat::expect_match(tail(transcript$prompts(), 1L), "Source for target cohort", fixed = TRUE)
})

testthat::test_that("CohortMethod study plan retains every reviewed outcome and guidance uses cohort selection", {
  transcript <- new_shell_transcript(c(
    "", "ACE inhibitor", "Statins", "Falls", "yes", "Fractures", "", "", "",
    "/ohdsi are both outcomes retained?", "/quit"
  ))
  dialogue_contexts <- list()
  fixture <- function(flow_name, body, url) {
    if (identical(flow_name, "workflow_context_dialogue")) {
      dialogue_contexts[[length(dialogue_contexts) + 1L]] <<- body$stage_context
      return(list(status = "ok", dialogue = list(answer = "Both outcomes remain in the study plan.")))
    }
    if (identical(flow_name, "phenotype_recommendation")) {
      return(list(recommendations = list(phenotype_recommendations = list())))
    }
    stop(sprintf("Unexpected fixture flow: %s", flow_name))
  }

  output <- utils::capture.output(
    result <- runStrategusCohortMethodsShell(
      outputDir = tempfile("multiple-outcome-guidance-"),
      interactive = TRUE,
      showBanner = FALSE,
      checkRuntime = FALSE,
      aiSupport = "enabled",
      inputProvider = transcript$readline,
      acpFlowCaller = fixture
    )
  )

  testthat::expect_identical(result$status, "quit")
  testthat::expect_match(paste(output, collapse = "\n"), "Outcome 1: Falls", fixed = TRUE)
  testthat::expect_match(paste(output, collapse = "\n"), "Outcome 2: Fractures", fixed = TRUE)
  testthat::expect_length(dialogue_contexts, 1L)
  testthat::expect_identical(dialogue_contexts[[1]]$current_step, "target_selection")
  testthat::expect_identical(dialogue_contexts[[1]]$step_label, "Target selection")
  testthat::expect_identical(dialogue_contexts[[1]]$entities$outcomes, c("Falls", "Fractures"))
  testthat::expect_true(transcript$expect_complete())
})

testthat::test_that("incidence intent splitting sends workflow context", {
  testthat::local_mocked_bindings(
    .studyAgentSlashCreateAcpClient = function(...) slashOhdsiAcpClient::acp_client(check = FALSE),
    .package = "slashOhdsiStrategusAssistant"
  )
  transcript <- new_shell_transcript(c("Pneumonia after antibiotics", "", "/quit"))
  request <- NULL
  result <- runStrategusIncidenceShell(
    outputDir = tempfile("incidence-split-context-"), interactive = TRUE, showBanner = FALSE,
    checkRuntime = FALSE, aiSupport = "enabled", inputProvider = transcript$readline,
    acpFlowCaller = function(flow_name, body, url) {
      testthat::expect_identical(flow_name, "phenotype_intent_split")
      request <<- body
      list(status = "ok", intent_split = list(status = "ok", target_statement = "Antibiotic users", outcome_statement = "Pneumonia", rationale = "Separate cohorts"))
    }
  )
  testthat::expect_identical(result$status, "quit")
  testthat::expect_identical(request$workflow_context, "incidence")
  testthat::expect_identical(request$study_intent, "Pneumonia after antibiotics")
})

testthat::test_that("empty incidence recommendations return to the source menu", {
  transcript <- new_shell_transcript(c(
    "", "ACE inhibitor", "Heart failure", "", "ai"
  ))
  fixture <- function(flow_name, body, url) {
    if (identical(flow_name, "phenotype_recommendation")) {
      return(list(
        recommendations = list(phenotype_recommendations = list()),
        fallback_reason = "no_direct_role_match"
      ))
    }
    stop(sprintf("Unexpected fixture flow: %s", flow_name))
  }

  testthat::expect_error(
    runStrategusIncidenceShell(
      outputDir = tempfile("shell-transcript-"),
      interactive = TRUE,
      showBanner = FALSE,
      checkRuntime = FALSE,
      aiSupport = "enabled",
      inputProvider = transcript$readline,
      acpFlowCaller = fixture
    ),
    "Shell transcript exhausted at prompt: Source for target cohort"
  )
  testthat::expect_match(tail(transcript$prompts(), 1L), "Source for target cohort", fixed = TRUE)
})

testthat::test_that("source menu re-prompts invalid input and preserves back", {
  invalid_then_valid <- new_shell_transcript(c("ACP", "file"))
  selected <- .studyAgentSlashChooseSelectionSourceMode(
    role_label = "target",
    allow_index = TRUE,
    interactive = TRUE,
    readline_with_navigation = invalid_then_valid$readline,
    is_back_signal = function(value) inherits(value, "workflow_navigation_signal")
  )
  testthat::expect_identical(selected, "file")
  testthat::expect_length(invalid_then_valid$prompts(), 2L)
  testthat::expect_true(invalid_then_valid$expect_complete())

  back <- new_shell_transcript("/back")
  selected_back <- .studyAgentSlashChooseSelectionSourceMode(
    role_label = "outcome",
    allow_index = TRUE,
    interactive = TRUE,
    readline_with_navigation = back$readline,
    is_back_signal = function(value) identical(value, "/back")
  )
  testthat::expect_identical(selected_back, "/back")
  testthat::expect_true(back$expect_complete())
})

testthat::test_that("invalid concept-set JSON re-prompts and accepts back", {
  transcript <- new_shell_transcript(c("json", "missing.json", "/back"))
  artifact_dir <- tempfile("review-transcript-")
  dir.create(artifact_dir, recursive = TRUE)
  review <- list(
    status = "needs_concept_review",
    candidate_count = 0L,
    review_urls = list(),
    concept_provenance = list(search_runs = list())
  )
  result <- .studyAgentSlashPmcReviewHandoff(
    role_label = "target",
    narrative = "test cohort",
    scope = list(),
    review = review,
    client = NULL,
    artifact_dir = artifact_dir,
    imported_definition_dir = tempfile("imports-"),
    readline_with_navigation = transcript$readline,
    is_back_signal = function(value) identical(value, "/back"),
    write_json = function(value, path) jsonlite::write_json(value, path, auto_unbox = TRUE)
  )
  testthat::expect_identical(result$action, "retry")
  testthat::expect_length(transcript$prompts(), 3L)
  testthat::expect_match(transcript$prompts()[[2]], "concept-set JSON", fixed = TRUE)
  testthat::expect_true(transcript$expect_complete())
})

testthat::test_that("resumed CSV review downloads missing review artifacts", {
  transcript <- new_shell_transcript(c("csv", "/ohdsi How do I review this CSV?", "/csv-help", "", "/ohdsi What am I approving?", "v", "REVISE", "source"))
  guidance_contexts <- list()
  dialogue <- new_workflow_dialogue_session(
    interactive = TRUE, input_provider = transcript$readline,
    study_intent_getter = function() "baclofen users",
    build_stage_context = function(studyIntent, dialogue_state) build_incidence_workflow_stage_context(studyIntent, dialogue_state),
    call_dialogue = function(stage_context, message) { guidance_contexts[[length(guidance_contexts) + 1L]] <<- stage_context; list(status = "ok") },
    render_response = function(response) invisible(NULL)
  )
  artifact_dir <- tempfile("resumed-csv-review-")
  dir.create(artifact_dir, recursive = TRUE)
  review <- list(
    status = "needs_concept_review",
    review_id = "review-1",
    candidate_count = 1L,
    review_urls = list(candidates_csv = "https://acp.example/review.csv", manifest = "https://acp.example/manifest.json"),
    concept_provenance = list(search_runs = list())
  )
  downloaded <- character()
  local_mocked_bindings(
    .studyAgentSlashAtlasAdvanceMultiReview = function(...) list(status = "not_configured"),
    .package = "slashOhdsiStrategusAssistant"
  )
  local_mocked_bindings(
    acp_download = function(client, path, destination) {
      downloaded <<- c(downloaded, path)
      if (grepl("manifest", path, fixed = TRUE)) {
        jsonlite::write_json(list(review_id = "review-1"), destination, auto_unbox = TRUE)
      } else {
        utils::write.csv(data.frame(
          concept_set_name = "Baclofen", concept_id = "1", concept_name = "Baclofen", domain = "Drug",
          standard_concept = "S", standard_concept_status = "standard", assessment_status = "candidate",
          precision_eligible = "TRUE", relationship_evidence = "direct", review_include_concept = "x",
          review_include_descendants = "", review_include_mapped = "", review_exclude_concepts = "",
          review_exclude_descendants = "", review_exclude_mapped = "", check.names = FALSE
        ), destination, row.names = FALSE)
      }
      invisible(destination)
    },
    .package = "slashOhdsiAcpClient"
  )

  result <- .studyAgentSlashPmcReviewHandoff(
    role_label = "target", narrative = "baclofen users", scope = list(index_event = "baclofen"), review = review,
    client = slashOhdsiAcpClient::acp_client(check = FALSE), artifact_dir = artifact_dir,
    imported_definition_dir = tempfile("imports-"), readline_with_navigation = function(prompt) dialogue$readline(prompt, allow_back = TRUE),
    is_back_signal = function(value) identical(value, "/back"),
    write_json = function(value, path) jsonlite::write_json(value, path, auto_unbox = TRUE), download = FALSE,
    set_dialogue_context = dialogue$set_context
  )

  testthat::expect_identical(result$action, "retry")
  testthat::expect_identical(vapply(guidance_contexts, function(x) x$legacy_context$review_step, character(1)), c("concept_csv_review", "concept_policy_approval"))
  testthat::expect_identical(guidance_contexts[[2]]$legacy_context$policy_preview[[1]]$concept_name, "Baclofen")
  testthat::expect_setequal(downloaded, c("https://acp.example/review.csv", "https://acp.example/manifest.json"))
  testthat::expect_true(file.exists(file.path(artifact_dir, "concept-review.csv")))
  testthat::expect_true(file.exists(file.path(artifact_dir, "concept-review-manifest.json")))
  testthat::expect_true(any(grepl("After completing your edits and saving the CSV", transcript$prompts(), fixed = TRUE)))
  testthat::expect_true(any(grepl("/csv-help: view review instructions", transcript$prompts(), fixed = TRUE)))
  testthat::expect_true(transcript$expect_complete())
})

testthat::test_that("concept-review guidance remains visible in a resumed review", {
  artifact_dir <- tempfile("resumed-disposition-")
  dir.create(artifact_dir, recursive = TRUE)
  on.exit(unlink(artifact_dir, recursive = TRUE), add = TRUE)
  local_mocked_bindings(
    .studyAgentSlashAtlasAdvanceMultiReview = function(...) list(status = "not_configured"),
    .package = "slashOhdsiStrategusAssistant"
  )
  transcript <- new_shell_transcript(c("source"))
  requirements <- list(list(id = "site", text = "Review upper and lower GI bleeding concepts.",
    kind = "other", disposition = "concept_review"))
  output <- capture.output(result <- .studyAgentSlashPmcReviewHandoff(
    role_label = "outcome", narrative = "GI bleed", scope = list(index_event = "GI bleed"),
    review = list(status = "needs_concept_review", review_id = "r1", candidate_count = 1L),
    client = NULL, artifact_dir = artifact_dir, imported_definition_dir = tempfile("imports-"),
    readline_with_navigation = transcript$readline, is_back_signal = function(x) identical(x, "/back"),
    write_json = function(value, path) jsonlite::write_json(value, path, auto_unbox = TRUE),
    download = FALSE, reviewed_requirements = requirements
  ))
  expect_identical(result$action, "retry")
  expect_true(any(grepl("Review upper and lower GI bleeding concepts", output, fixed = TRUE)))
  saved <- jsonlite::read_json(file.path(artifact_dir, "review-state.json"), simplifyVector = FALSE)
  expect_identical(saved$reviewed_requirements[[1]]$disposition, "concept_review")
})

testthat::test_that("concept review revise reruns retrieval with only the updated search term", {
  transcript <- new_shell_transcript(c("revise", "baclofen", "json", "/back"))
  artifact_dir <- tempfile("revised-concept-review-")
  dir.create(artifact_dir, recursive = TRUE)
  review <- list(status = "needs_concept_review", candidate_count = 0L, review_urls = list(), concept_provenance = list(search_runs = list()))
  revised_scope <- NULL
  local_mocked_bindings(
    .studyAgentSlashAtlasAdvanceMultiReview = function(...) list(status = "not_configured"),
    .studyAgentSlashAcpPhenotypeMakeComputable = function(client, narrative_statement, confirmed_scope, scope, ...) {
      revised_scope <<- scope
      review
    },
    .package = "slashOhdsiStrategusAssistant"
  )

  result <- .studyAgentSlashPmcReviewHandoff(
    role_label = "target", narrative = "new oral baclofen users",
    scope = list(index_event = "New prescription for oral baclofen", entry_limit = "First"), review = review,
    client = NULL, artifact_dir = artifact_dir, imported_definition_dir = tempfile("imports-"),
    readline_with_navigation = transcript$readline, is_back_signal = function(value) identical(value, "/back"),
    write_json = function(value, path) jsonlite::write_json(value, path, auto_unbox = TRUE)
  )

  testthat::expect_identical(result$action, "retry")
  testthat::expect_identical(revised_scope$index_event, "baclofen")
  testthat::expect_identical(revised_scope$entry_limit, "First")
  testthat::expect_true(file.exists(file.path(artifact_dir, "concept-review-revised-request.json")))
  testthat::expect_true(transcript$expect_complete())
})

testthat::test_that("Atlas review errors return to the saved review instead of ending the shell", {
  artifact_dir <- tempfile("atlas-review-error-")
  dir.create(artifact_dir, recursive = TRUE)
  review <- list(status = "needs_concept_review", candidate_count = 0L, review_urls = list(), concept_provenance = list(search_runs = list()))
  local_mocked_bindings(
    .studyAgentSlashAtlasAdvanceMultiReview = function(...) stop("Atlas/WebAPI request failed (HTTP 401)"),
    .package = "slashOhdsiStrategusAssistant"
  )

  result <- .studyAgentSlashPmcReviewHandoff(
    role_label = "target", narrative = "baclofen users", scope = list(index_event = "baclofen"), review = review,
    client = NULL, artifact_dir = artifact_dir, imported_definition_dir = tempfile("imports-"),
    readline_with_navigation = function(prompt) stop("No prompt should be requested after Atlas failure."),
    is_back_signal = function(value) FALSE,
    write_json = function(value, path) jsonlite::write_json(value, path, auto_unbox = TRUE)
  )

  testthat::expect_identical(result$action, "retry")
  testthat::expect_true(file.exists(file.path(artifact_dir, "review-state.json")))
})

testthat::test_that("CohortMethod checkpoints reviewed statements before cohort acquisition", {
  output_dir <- tempfile("cohort-method-intent-checkpoint-")
  answers <- c("", "ACE inhibitor users", "Statin users", "Heart failure", "", "", "")
  input_provider <- function(prompt) {
    if (grepl("Source for target cohort", prompt, fixed = TRUE)) {
      stop("stop after intent checkpoint")
    }
    value <- answers[[1L]]
    answers <<- answers[-1L]
    value
  }

  testthat::expect_error(
    runStrategusCohortMethodsShell(
      outputDir = output_dir, interactive = TRUE, showBanner = FALSE,
      checkRuntime = FALSE, aiSupport = "disabled", inputProvider = input_provider
    ),
    "stop after intent checkpoint"
  )
  saved <- jsonlite::read_json(file.path(output_dir, "outputs", "manual_intent.json"), simplifyVector = FALSE)
  testthat::expect_identical(saved$target_statement, "ACE inhibitor users")
  testthat::expect_identical(saved$comparator_statement, "Statin users")
  testthat::expect_identical(saved$outcome_statement, "Heart failure")
})

testthat::test_that("incidence role-statement back returns to target entry", {
  transcript <- new_shell_transcript(c("", "ACE inhibitor", "/back"))
  testthat::expect_error(
    runStrategusIncidenceShell(
      outputDir = tempfile("shell-transcript-"), interactive = TRUE,
      showBanner = FALSE, checkRuntime = FALSE, aiSupport = "disabled",
      inputProvider = transcript$readline
    ),
    "Shell transcript exhausted at prompt: Write a statement for the target cohort"
  )
  testthat::expect_match(tail(transcript$prompts(), 1L), "Write a statement for the target cohort", fixed = TRUE)
})

testthat::test_that("CohortMethod role-statement back returns to target entry", {
  transcript <- new_shell_transcript(c("", "ACE inhibitor", "/back"))
  testthat::expect_error(
    runStrategusCohortMethodsShell(
      outputDir = tempfile("shell-transcript-"), interactive = TRUE,
      showBanner = FALSE, checkRuntime = FALSE, aiSupport = "disabled",
      inputProvider = transcript$readline
    ),
    "Shell transcript exhausted at prompt: Write a statement for the target cohort"
  )
  testthat::expect_match(tail(transcript$prompts(), 1L), "Write a statement for the target cohort", fixed = TRUE)
})

testthat::test_that("CohortMethod keeps two independently acquired outcome cohorts", {
  fixture_dir <- tempfile("multi-outcome-fixtures-")
  dir.create(fixture_dir, recursive = TRUE)
  target_path <- write_shell_circe_fixture(file.path(fixture_dir, "target.json"), 101L, "ACE inhibitor")
  comparator_path <- write_shell_circe_fixture(file.path(fixture_dir, "comparator.json"), 102L, "Statins")
  outcome_one_path <- write_shell_circe_fixture(file.path(fixture_dir, "outcome-one.json"), 103L, "Cystitis")
  outcome_two_path <- write_shell_circe_fixture(file.path(fixture_dir, "outcome-two.json"), 104L, "Renal failure")
  output_dir <- file.path(fixture_dir, "workflow")
  transcript <- new_shell_transcript(c(
    "", "ACE inhibitor", "Statins", "Cystitis", "y", "Renal failure", "n", "", "",
    "file", target_path, "y", "y", "", "file", comparator_path, "y", "", "file",
    paste(outcome_one_path, outcome_two_path, sep = ","), "y", "n"
  ))
  improvement_roles <- character(0)
  outcome_item_counts <- integer(0)
  improvement_fixture <- function(flow_name, body, url) {
    if (!identical(flow_name, "phenotype_improvements")) stop(sprintf("Unexpected fixture flow: %s", flow_name))
    role <- as.character(body$role %||% "")
    improvement_roles <<- c(improvement_roles, role)
    if (identical(role, "outcome")) {
      outcome_item_counts <<- c(outcome_item_counts, length(outcome_item_counts) == 0L)
      return(list(phenotype_improvements = if (length(outcome_item_counts) == 1L) list(list(summary = "Review first outcome")) else list()))
    }
    list(phenotype_improvements = list())
  }
  testthat::expect_error(
    runStrategusCohortMethodsShell(
      outputDir = output_dir, interactive = TRUE, showBanner = FALSE,
      checkRuntime = FALSE, aiSupport = "enabled", inputProvider = transcript$readline,
      acpFlowCaller = improvement_fixture
    ),
    "Shell transcript exhausted at prompt: Press Enter to continue to study configuration"
  )
  testthat::expect_identical(improvement_roles, c("target", "comparator", "outcome", "outcome"))
  testthat::expect_identical(outcome_item_counts, c(1L, 0L))
  selected_outcomes <- list.files(file.path(output_dir, "selected-outcome-cohorts"), pattern = "\\.json$", full.names = TRUE)
  testthat::expect_length(selected_outcomes, 2L)
  selected_names <- vapply(selected_outcomes, function(path) jsonlite::read_json(path, simplifyVector = FALSE)$name, character(1))
  testthat::expect_setequal(selected_names, c("Cystitis", "Renal failure"))
  testthat::expect_length(transcript$prompts(), 23L)
})

testthat::test_that("CohortMethod free-text settings use the injected ACP recommendation", {
  fixture_dir <- tempfile("analytic-settings-fixtures-")
  dir.create(fixture_dir, recursive = TRUE)
  target_path <- write_shell_circe_fixture(file.path(fixture_dir, "target.json"), 201L, "ACE inhibitor")
  comparator_path <- write_shell_circe_fixture(file.path(fixture_dir, "comparator.json"), 202L, "Statins")
  outcome_path <- write_shell_circe_fixture(file.path(fixture_dir, "outcome.json"), 203L, "Heart failure")
  output_dir <- file.path(fixture_dir, "workflow")
  transcript <- new_shell_transcript(c(
    "", "ACE inhibitor", "Statins", "Heart failure", "n", "", "", "file", target_path,
    "y", "n", "", "file", comparator_path, "n", "", "file", outcome_path, "n", "",
    "", "", "", "", "n", "n", "", ""
  ))
  calls <- character(0)
  fixture <- function(flow_name, body, url) {
    calls <<- c(calls, flow_name)
    testthat::expect_identical(flow_name, "cohort_methods_specifications_recommendation")
    list(
      status = "ok",
      recommendation = list(
        profile_name = "Fixture-recommended analytic settings",
        study_population = list(), time_at_risk = list(),
        propensity_score_adjustment = list(), outcome_model = list()
      )
    )
  }

  testthat::expect_error(
    runStrategusCohortMethodsShell(
      outputDir = output_dir, interactive = TRUE, showBanner = FALSE,
      checkRuntime = FALSE, aiSupport = "enabled",
      analyticSettingsDescription = "New-user comparative study",
      inputProvider = transcript$readline, acpFlowCaller = fixture
    ),
    "Shell transcript exhausted at prompt: Press Enter to continue to Keeper review options"
  )
  recommendation_path <- file.path(output_dir, "outputs", "cm_analytic_settings_recommendation.json")
  testthat::expect_true(file.exists(recommendation_path))
  recommendation <- jsonlite::read_json(recommendation_path, simplifyVector = FALSE)
  testthat::expect_identical(recommendation$profile_name, "Fixture-recommended analytic settings")
  testthat::expect_identical(calls, "cohort_methods_specifications_recommendation")
  testthat::expect_length(transcript$prompts(), 29L)
})

testthat::test_that("incidence keeps two outcomes when only the first has improvements", {
  fixture_dir <- tempfile("incidence-multi-outcome-fixtures-")
  dir.create(fixture_dir, recursive = TRUE)
  target_path <- write_shell_circe_fixture(file.path(fixture_dir, "target.json"), 301L, "ACE inhibitor")
  outcome_one_path <- write_shell_circe_fixture(file.path(fixture_dir, "outcome-one.json"), 302L, "Cough")
  outcome_two_path <- write_shell_circe_fixture(file.path(fixture_dir, "outcome-two.json"), 303L, "Renal failure")
  output_dir <- file.path(fixture_dir, "workflow")
  transcript <- new_shell_transcript(c(
    "", "ACE inhibitor", "Cough", "", "file", target_path, "y", "n", "file",
    paste(outcome_one_path, outcome_two_path, sep = ","), "y", "n"
  ))
  improvement_ids <- integer(0)
  outcome_item_counts <- integer(0)
  improvement_fixture <- function(flow_name, body, url) {
    if (!identical(flow_name, "phenotype_improvements")) stop(sprintf("Unexpected fixture flow: %s", flow_name))
    cohort_id <- as.integer(body$cohorts[[1]]$id)
    improvement_ids <<- c(improvement_ids, cohort_id)
    outcome_item_counts <<- c(outcome_item_counts, cohort_id == 302L)
    list(phenotype_improvements = if (cohort_id == 302L) list(list(summary = "Review first outcome")) else list())
  }
  testthat::expect_error(
    runStrategusIncidenceShell(
      outputDir = output_dir, interactive = TRUE, showBanner = FALSE,
      checkRuntime = FALSE, aiSupport = "enabled", inputProvider = transcript$readline,
      acpFlowCaller = improvement_fixture
    ),
    "Shell transcript exhausted at prompt: Use these time-at-risk and strata settings"
  )
  testthat::expect_identical(improvement_ids, c(302L, 303L))
  testthat::expect_identical(outcome_item_counts, c(1L, 0L))
  selected_outcomes <- list.files(file.path(output_dir, "selected-outcome-cohorts"), pattern = "\\.json$", full.names = TRUE)
  testthat::expect_length(selected_outcomes, 2L)
  selected_names <- vapply(selected_outcomes, function(path) jsonlite::read_json(path, simplifyVector = FALSE)$name, character(1))
  testthat::expect_setequal(selected_names, c("Cough", "Renal failure"))
})

testthat::test_that("incidence time-at-risk wizard recovers invalid values and persists strata", {
  fixture_dir <- tempfile("incidence-tar-fixtures-")
  dir.create(fixture_dir, recursive = TRUE)
  target_path <- write_shell_circe_fixture(file.path(fixture_dir, "target.json"), 501L, "ACE inhibitor")
  outcome_path <- write_shell_circe_fixture(file.path(fixture_dir, "outcome.json"), 502L, "Cough")
  output_dir <- file.path(fixture_dir, "workflow")
  transcript <- new_shell_transcript(c(
    "", "ACE inhibitor", "Cough", "", "file", target_path, "y", "n", "file", outcome_path,
    "n", "n", "bad", "/back", "1", "7", "Thirty days", "start", "0", "start", "30", "/ohdsi What window did I enter?", "7", "n", "y", "y", "18,65"
  ))
  tar_context <- NULL
  testthat::expect_error(
    runStrategusIncidenceShell(
      outputDir = output_dir, interactive = TRUE, showBanner = FALSE,
      checkRuntime = FALSE, aiSupport = "enabled", inputProvider = transcript$readline,
      acpFlowCaller = function(flow_name, body, url) {
        if (!identical(flow_name, "workflow_context_dialogue")) stop("Unexpected ACP flow")
        tar_context <<- body$stage_context
        list(status = "ok", dialogue = list(answer = "Review the selected window."))
      }
    ),
    "Shell transcript exhausted at prompt: Run Keeper review now"
  )
  settings <- jsonlite::read_json(file.path(output_dir, "analysis-settings", "time_at_risk_settings.json"), simplifyVector = FALSE)
  testthat::expect_identical(tar_context$legacy_context$entered_time_at_risk_definitions[[1]]$endOffset, 30L)
  testthat::expect_identical(settings$time_at_risk_defs[[1]]$id, 7L)
  testthat::expect_identical(settings$time_at_risk_defs[[1]]$name, "Thirty days")
  testthat::expect_identical(settings$time_at_risk_defs[[1]]$endOffset, 30L)
  testthat::expect_identical(settings$analysis_tar_ids, 7L)
  testthat::expect_false(settings$strata_settings$byYear)
  testthat::expect_true(settings$strata_settings$byGender)
  testthat::expect_true(settings$strata_settings$byAge)
  testthat::expect_identical(settings$strata_settings$ageBreaks, list(18L, 65L))
  testthat::expect_equal(sum(grepl("Number of time-at-risk definitions", transcript$prompts(), fixed = TRUE)), 3L)
})
testthat::test_that("accepted incidence improvement patches only its selected outcome", {
  fixture_dir <- tempfile("incidence-improvement-mutation-")
  dir.create(fixture_dir, recursive = TRUE)
  target_path <- write_shell_circe_fixture(file.path(fixture_dir, "target.json"), 601L, "ACE inhibitor")
  first_path <- write_shell_circe_fixture(file.path(fixture_dir, "first.json"), 602L, "Cough")
  second_path <- write_shell_circe_fixture(file.path(fixture_dir, "second.json"), 603L, "Renal failure")
  output_dir <- file.path(fixture_dir, "workflow")
  transcript <- new_shell_transcript(c(
    "", "ACE inhibitor", "Cough", "", "file", target_path, "y", "n", "file",
    paste(first_path, second_path, sep = ","), "y", "y", "y"
  ))
  fixture <- function(flow_name, body, url) {
    testthat::expect_identical(flow_name, "phenotype_improvements")
    cohort_id <- as.integer(body$cohorts[[1]]$id)
    list(phenotype_improvements = if (cohort_id == 602L) {
      list(list(summary = "Rename selected outcome", actions = list(list(type = "set", path = "/name", value = "Cough reviewed"))))
    } else list())
  }
  testthat::expect_error(
    runStrategusIncidenceShell(
      outputDir = output_dir, interactive = TRUE, showBanner = FALSE,
      checkRuntime = FALSE, aiSupport = "enabled", inputProvider = transcript$readline,
      acpFlowCaller = fixture
    ),
    "Shell transcript exhausted at prompt: Run Keeper review now"
  )
  patched_first <- jsonlite::read_json(file.path(output_dir, "patched-outcome-cohorts", "602.json"), simplifyVector = FALSE)
  testthat::expect_identical(patched_first$name, "Cough reviewed")
  testthat::expect_false(file.exists(file.path(output_dir, "patched-outcome-cohorts", "603.json")))
  original_second <- jsonlite::read_json(file.path(output_dir, "selected-outcome-cohorts", "603.json"), simplifyVector = FALSE)
  testthat::expect_identical(original_second$name, "Renal failure")
})



testthat::test_that("CohortMethod step-by-step wizard recovers an invalid parameter", {
  values <- c("", "", "", "", "invalid", "7")
  position <- 0L
  prompts <- character(0)
  next_value <- function(prompt) {
    position <<- position + 1L
    prompts <<- c(prompts, prompt)
    if (position > length(values)) return(if (identical(prompt, "Analytic settings profile name")) "Stepwise fixture" else "")
    values[[position]]
  }
  io <- list(
    section_header = function(label) invisible(NULL),
    text = function(prompt, default = "", allow_blank = FALSE) next_value(prompt),
    yesno = function(prompt, default = TRUE) {
      value <- tolower(trimws(next_value(prompt)))
      if (!nzchar(value)) return(default)
      value %in% c("y", "yes", "true", "1")
    },
    choice = function(prompt, choices, default, labels = choices) {
      value <- trimws(next_value(prompt))
      if (!nzchar(value)) return(default)
      index <- suppressWarnings(as.integer(value))
      if (!is.na(index) && index >= 1L && index <= length(choices)) return(choices[[index]])
      if (value %in% choices) return(value)
      stop(sprintf("Invalid choice fixture value: %s", value))
    },
    integer = function(prompt, default, min_value = NULL, allow_negative = TRUE) {
      repeat {
        value <- trimws(next_value(prompt))
        parsed <- if (!nzchar(value)) as.integer(default) else suppressWarnings(as.integer(value))
        if (is.na(parsed)) next
        if (!allow_negative && parsed < 0L) next
        if (!is.null(min_value) && parsed < min_value) next
        return(parsed)
      }
    },
    numeric = function(prompt, default, min_value = NULL) as.numeric(default)
  )
  defaults <- .studyAgentDefaultCohortMethodAnalyticSettings()
  result <- .studyAgentCollectStepByStepAnalyticSettings(
    default_settings = defaults, seed_settings = defaults, interactive = TRUE, io = io
  )
  testthat::expect_identical(result$settings$create_study_population$riskWindowStart, 7L)
  testthat::expect_gte(position, length(values))
  testthat::expect_identical(result$settings$profile_name, "Stepwise fixture")
  testthat::expect_equal(sum(prompts == "Risk window start (days)"), 2L)
})

testthat::test_that("noninteractive CohortMethod recovery preserves saved analytic settings", {
  defaults <- .studyAgentDefaultCohortMethodAnalyticSettings()
  saved <- defaults
  saved$profile_name <- "Interrupted wizard recovery"
  saved$source <- "saved_interactive_wizard"
  saved$create_study_population$riskWindowStart <- 1L
  saved$create_study_population$removeDuplicateSubjects <- "keep first"
  saved$get_db_cohort_method_data$removeDuplicateSubjects <- "remove all"
  saved$fit_outcome_model$stratified <- TRUE

  recovered <- .studyAgentCollectStepByStepAnalyticSettings(
    default_settings = defaults,
    seed_settings = saved,
    interactive = FALSE
  )$settings

  testthat::expect_identical(recovered$profile_name, "Interrupted wizard recovery")
  testthat::expect_identical(recovered$source, "saved_interactive_wizard")
  testthat::expect_identical(recovered$create_study_population$riskWindowStart, 1L)
  testthat::expect_identical(recovered$create_study_population$removeDuplicateSubjects, "keep first")
  testthat::expect_identical(recovered$get_db_cohort_method_data$removeDuplicateSubjects, "remove all")
  testthat::expect_true(recovered$fit_outcome_model$stratified)
})

testthat::test_that("incidence no-AI workflow acquires local cohorts and generates scripts", {
  fixture_dir <- tempfile("incidence-no-ai-fixtures-")
  dir.create(fixture_dir, recursive = TRUE)
  target_path <- write_shell_circe_fixture(file.path(fixture_dir, "target.json"), 701L, "ACE inhibitor")
  outcome_path <- write_shell_circe_fixture(file.path(fixture_dir, "outcome.json"), 702L, "Cough")
  output_dir <- file.path(fixture_dir, "workflow")
  transcript <- new_shell_transcript(c(
    "", "ACE inhibitor", "Cough", "", "file", target_path, "y", "file", outcome_path, "y", "n"
  ))
  no_acp_call <- function(...) stop("ACP must not be called when aiSupport is disabled.")

  result <- runStrategusIncidenceShell(
    outputDir = output_dir, interactive = TRUE, showBanner = FALSE,
    checkRuntime = FALSE, aiSupport = "disabled", inputProvider = transcript$readline,
    acpFlowCaller = no_acp_call
  )

  testthat::expect_true(transcript$expect_complete())
  testthat::expect_true(file.exists(file.path(output_dir, "selected-target-cohorts", "701.json")))
  testthat::expect_true(file.exists(file.path(output_dir, "selected-outcome-cohorts", "702.json")))
  testthat::expect_true(file.exists(file.path(output_dir, "analysis-settings", "time_at_risk_settings.json")))
  testthat::expect_true(file.exists(file.path(output_dir, "scripts", "03_generate_cohorts.R")))
  testthat::expect_true(file.exists(file.path(output_dir, "scripts", "06_diagnostics.R")))
  testthat::expect_true(file.exists(file.path(output_dir, "scripts", "07_incidence_spec.R")))
  for (script_name in c("03_generate_cohorts.R", "06_diagnostics.R", "07_incidence_spec.R")) {
    script_lines <- readLines(file.path(output_dir, "scripts", script_name), warn = FALSE)
    testthat::expect_true(any(grepl("validateStrategusExecutionConfiguration(base_dir)", script_lines, fixed = TRUE)))
  }
  incidence_script <- readLines(file.path(output_dir, "scripts", "07_incidence_spec.R"), warn = FALSE)
  testthat::expect_true(any(grepl(
    "createOutcomeDef\\(id = as.integer\\(id\\), name = row\\$cohortName\\[1\\], cohortId = as.integer\\(id\\)\\)",
    incidence_script
  )))
  testthat::expect_true(any(grepl("incidence_result_validation.json", incidence_script, fixed = TRUE)))
  testthat::expect_true(any(grepl("incidence_zero_outcome_validation.sql", incidence_script, fixed = TRUE)))
  testthat::expect_true(any(grepl("ANALYTICAL REVIEW REQUIRED", incidence_script, fixed = TRUE)))
  testthat::expect_true(any(grepl("results_acceptable_for_final_interpretation", incidence_script, fixed = TRUE)))
  testthat::expect_true(any(grepl("EXECUTION REVIEW REQUIRED", incidence_script, fixed = TRUE)))
  testthat::expect_silent(parse(file = file.path(output_dir, "scripts", "07_incidence_spec.R")))
  generated_expressions <- as.list(parse(file = file.path(output_dir, "scripts", "07_incidence_spec.R")))
  validation_definition <- Filter(function(expression) {
    is.call(expression) && identical(as.character(expression[[1]]), "<-") &&
      is.symbol(expression[[2]]) && identical(as.character(expression[[2]]), "write_incidence_analytical_validation")
  }, generated_expressions)
  testthat::expect_length(validation_definition, 1L)
  validation_root <- tempfile("incidence-zero-outcomes-")
  validation_results_root <- file.path(validation_root, "results")
  validation_settings_dir <- file.path(validation_root, "analysis-settings")
  dir.create(file.path(validation_results_root, "CohortIncidenceModule"), recursive = TRUE)
  dir.create(validation_settings_dir, recursive = TRUE)
  utils::write.csv(data.frame(OUTCOMES = c(0L, 0L)), file.path(validation_results_root, "CohortIncidenceModule", "ci_incidence_summary.csv"), row.names = FALSE)
  validation_environment <- new.env(parent = asNamespace("slashOhdsiStrategusAssistant"))
  validation_environment$analysis_settings_dir <- validation_settings_dir
  validation_environment$resolved_results_root <- validation_results_root
  validation_environment$exec <- list(workDatabaseSchema = "work", cohortTable = "cohort")
  validation_environment$connectionDetails <- list(dbms = "postgresql")
  validation_environment$target_ids <- 701L
  validation_environment$outcome_ids <- 702L
  eval(validation_definition[[1]], envir = validation_environment)
  validation <- validation_environment$write_incidence_analytical_validation(list(overall_status = "success"))
  testthat::expect_identical(validation$analytical_validation_status, "review_required")
  testthat::expect_true(file.exists(file.path(validation_settings_dir, "incidence_result_validation.json")))
  validation_sql <- paste(readLines(file.path(validation_settings_dir, "incidence_zero_outcome_validation.sql"), warn = FALSE), collapse = "\n")
  testthat::expect_match(validation_sql, "INTERVAL'1 day'", fixed = TRUE)
  state <- jsonlite::read_json(file.path(output_dir, "outputs", "study_agent_state.json"), simplifyVector = FALSE)
  testthat::expect_identical(state$acp_capability_status, "disabled_by_user")
  testthat::expect_true(state$skip_phenotype_improvements)
})

testthat::test_that("CohortMethod no-AI workflow acquires local cohorts and generates scripts", {
  fixture_dir <- tempfile("cohort-method-no-ai-fixtures-")
  dir.create(fixture_dir, recursive = TRUE)
  target_path <- write_shell_circe_fixture(file.path(fixture_dir, "target.json"), 711L, "ACE inhibitor")
  comparator_path <- write_shell_circe_fixture(file.path(fixture_dir, "comparator.json"), 712L, "Statins")
  outcome_path <- write_shell_circe_fixture(file.path(fixture_dir, "outcome.json"), 713L, "Heart failure")
  output_dir <- file.path(fixture_dir, "workflow")
  transcript <- new_shell_transcript(c(
    "", "ACE inhibitor", "Statins", "Heart failure", "", "", "", "file", target_path,
    "y", "", "file", comparator_path, "", "file", outcome_path, rep("", 24L)
  ))
  no_acp_call <- function(...) stop("ACP must not be called when aiSupport is disabled.")

  result <- runStrategusCohortMethodsShell(
    outputDir = output_dir, interactive = TRUE, showBanner = FALSE,
    checkRuntime = FALSE, aiSupport = "disabled", inputProvider = transcript$readline,
    acpFlowCaller = no_acp_call
  )

  testthat::expect_true(transcript$expect_complete())
  testthat::expect_true(file.exists(file.path(output_dir, "selected-target-cohorts", "711.json")))
  testthat::expect_true(file.exists(file.path(output_dir, "selected-comparator-cohorts", "712.json")))
  testthat::expect_true(file.exists(file.path(output_dir, "selected-outcome-cohorts", "713.json")))
  state <- jsonlite::read_json(file.path(output_dir, "outputs", "study_agent_state.json"), simplifyVector = FALSE)
  testthat::expect_true(file.exists(state$manual_inputs_path))
  testthat::expect_true(file.exists(file.path(output_dir, "scripts", "03_generate_cohorts.R")))
  testthat::expect_true(file.exists(file.path(output_dir, "scripts", "07_cm_spec.R")))
  for (script_name in c("03_generate_cohorts.R", "06_diagnostics.R", "07_cm_spec.R")) {
    script_lines <- readLines(file.path(output_dir, "scripts", script_name), warn = FALSE)
    testthat::expect_true(any(grepl("validateStrategusExecutionConfiguration(base_dir)", script_lines, fixed = TRUE)))
    testthat::expect_silent(parse(file = file.path(output_dir, "scripts", script_name)))
  }
  cm_spec_script <- readLines(file.path(output_dir, "scripts", "07_cm_spec.R"), warn = FALSE)
  testthat::expect_true(any(grepl("strategus_execution_progress.json", cm_spec_script, fixed = TRUE)))
  testthat::expect_true(any(grepl("noiseLevel = 'quiet'", cm_spec_script, fixed = TRUE)))
  testthat::expect_true(any(grepl("RStudio Escape or terminal Ctrl+C", cm_spec_script, fixed = TRUE)))
  testthat::expect_true(any(grepl("results_acceptable_for_final_interpretation", cm_spec_script, fixed = TRUE)))
  testthat::expect_true(any(grepl("EXECUTION REVIEW REQUIRED", cm_spec_script, fixed = TRUE)))
  testthat::expect_identical(state$acp_capability_status, "disabled_by_user")
  testthat::expect_true(state$skip_phenotype_improvements)
  testthat::expect_identical(state$analytic_settings_mode, "step_by_step")
  testthat::expect_true(isTRUE(state$analytic_settings_confirmed))
})

testthat::test_that("CohortMethod analytic-settings back restarts the settings stage", {
  fixture_dir <- tempfile("cohort-method-analytic-back-")
  dir.create(fixture_dir, recursive = TRUE)
  target_path <- write_shell_circe_fixture(file.path(fixture_dir, "target.json"), 721L, "ACE inhibitor")
  comparator_path <- write_shell_circe_fixture(file.path(fixture_dir, "comparator.json"), 722L, "Statins")
  outcome_path <- write_shell_circe_fixture(file.path(fixture_dir, "outcome.json"), 723L, "Heart failure")
  prompts <- character(0)
  back_sent <- FALSE
  input_provider <- function(prompt) {
    prompts <<- c(prompts, prompt)
    if (grepl("^Write a statement for the target cohort", prompt)) return("ACE inhibitor")
    if (grepl("^Write a statement for the comparator cohort", prompt)) return("Statins")
    if (grepl("^Write a statement for the outcome cohort", prompt)) return("Heart failure")
    if (grepl("^Source for target cohort", prompt)) return("file")
    if (grepl("^Source for comparator cohort", prompt)) return("file")
    if (grepl("^Source for outcome cohort", prompt)) return("file")
    if (grepl("^Path to target cohort JSON file", prompt)) return(target_path)
    if (grepl("^Path to comparator cohort JSON file", prompt)) return(comparator_path)
    if (grepl("^Path to outcome cohort JSON file", prompt)) return(outcome_path)
    if (grepl("^Study start date", prompt)) {
      if (!back_sent) {
        back_sent <<- TRUE
        return("/back")
      }
      stop("analytic-settings stage restarted")
    }
    ""
  }

  testthat::expect_error(
    runStrategusCohortMethodsShell(
      outputDir = file.path(fixture_dir, "workflow"), interactive = TRUE,
      showBanner = FALSE, checkRuntime = FALSE, aiSupport = "disabled",
      inputProvider = input_provider,
      acpFlowCaller = function(...) stop("ACP must not be called when aiSupport is disabled.")
    ),
    "analytic-settings stage restarted"
  )
  testthat::expect_true(back_sent)
  testthat::expect_equal(sum(grepl("^Study start date", prompts)), 2L)
})

testthat::test_that("AI-enabled incidence ACP failures are safe", {
  transcript <- new_shell_transcript(c("", "ACE inhibitor", "Cough", "", "ai"))
  result <- tryCatch(
    runStrategusIncidenceShell(
      outputDir = (output_dir <- tempfile("incidence-acp-failure-")),
      interactive = TRUE, showBanner = FALSE, checkRuntime = FALSE,
      aiSupport = "enabled", inputProvider = transcript$readline,
      acpFlowCaller = function(...) stop("embedding provider connection refused")
    ),
    error = identity
  )
  testthat::expect_s3_class(result, "study_agent_acp_failure")
  testthat::expect_match(conditionMessage(result), "contact the ACP service administrator", fixed = TRUE)
  testthat::expect_false(grepl("embedding provider", conditionMessage(result), fixed = TRUE))
})

testthat::test_that("AI-enabled CohortMethod ACP failures are safe", {
  transcript <- new_shell_transcript(c("compare ACE inhibitors with statins for heart failure", ""))
  result <- tryCatch(
    runStrategusCohortMethodsShell(
      outputDir = tempfile("cohort-method-acp-failure-"),
      studyIntent = "compare ACE inhibitors with statins for heart failure",
      interactive = TRUE, showBanner = FALSE, checkRuntime = FALSE,
      aiSupport = "enabled", inputProvider = transcript$readline,
      acpFlowCaller = function(...) stop("embedding provider connection refused")
    ),
    error = identity
  )
  testthat::expect_s3_class(result, "study_agent_acp_failure")
  testthat::expect_match(conditionMessage(result), "contact the ACP service administrator", fixed = TRUE)
  testthat::expect_false(grepl("embedding provider", conditionMessage(result), fixed = TRUE))
})
