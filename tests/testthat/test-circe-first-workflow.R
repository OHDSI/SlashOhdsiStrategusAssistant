test_that("bounded Circe workflow resumes candidate review and preserves explicit decisions", {
  root <- tempfile("circe-workflow-")
  dir.create(root)
  imports <- file.path(root, "imports")
  dir.create(imports)
  fixture <- jsonlite::read_json(testthat::test_path("..", "fixtures", "circe_first", "drug_condition_age.json"), simplifyVector = FALSE)
  digest <- paste(rep("a", 64L), collapse = "")
  policy_digest <- paste(rep("b", 64L), collapse = "")
  expression_digest <- paste(rep("c", 64L), collapse = "")
  technical_digest <- paste(rep("d", 64L), collapse = "")
  complete <- FALSE
  call <- function(action, ...) {
    args <- list(...)
    switch(action,
      capabilities = list(status = "available", runtime_compatibility = "not_checked", vocabulary_provider = "not_checked",
                          patterns = list(list(id = "drug_condition_age_overlap_v1", operation_available = TRUE))),
      assess_scope = list(status = "scope_review_required", scope_digest = digest),
      retrieve = list(status = "needs_concept_review", lanes = list(
        list(domain = "Drug", concept_set_name = "Drug A", returned_count = 1L, matched_count = 1L, truncated = FALSE,
             candidates = list(list(conceptId = 300001L, conceptName = "Drug A", domainId = "Drug", vocabularyId = "X", standardConcept = "S"))),
        list(domain = "Condition", concept_set_name = "Condition B", returned_count = 1L, matched_count = 1L, truncated = FALSE,
             candidates = list(list(conceptId = 300002L, conceptName = "Condition B", domainId = "Condition", vocabularyId = "X", standardConcept = "S"))))),
      assess_policy = list(status = "policy_review_required", scope_digest = digest, policy_digest = policy_digest, concept_policies = args$concept_policies),
      draft = {
        expression <- fixture
        expression$ConceptSets[[1]]$name <- "Drug A"; expression$ConceptSets[[2]]$name <- "Condition B"
        list(status = "draft", concept_policies = args$concept_policies, circe_expression = expression)
      },
      assess_review = list(snapshot_digests = list(scope = digest, concept_policies = policy_digest), policy_comparison = list(status = "matched")),
      check = list(technical_validation = if (complete) "passed" else "incomplete", coverage = list(status = if (complete) "complete" else "incomplete"),
                   snapshot_digests = list(scope = digest, concept_policies = policy_digest, circe_expression = expression_digest),
                   technical_check_digest = technical_digest, capr = list(status = "capr_unavailable", message = "synthetic limitation")),
      approve = list(status = "approved", circe_expression = args$snapshot$circe_expression, concept_policies = args$snapshot$concept_policies,
                     snapshot_digests = list(circe_expression = expression_digest), technical_check = list(capr = list(status = "capr_unavailable")), clinical_review = "not_assessed")
    )
  }
  contexts <- list()
  record_context <- function(step, role, context) { contexts[[length(contexts) + 1L]] <<- context }
  ask_from <- function(values) {
    i <- 0L
    function(prompt) { i <<- i + 1L; if (i > length(values)) stop(paste("Unexpected prompt", prompt)); values[[i]] }
  }
  first <- .studyAgentSlashCirceFirstWorkflow("target", "New users of Drug A", NULL, root, imports,
    ask_from(c("/capabilities", "Reviewed Drug A cohort", "Drug A", "Condition B", "18", "365", "180", "-365", "0", "30", "0", "20", "complete", "approve scope", "later")),
    function(x) FALSE, call_flow = call, set_dialogue_context = record_context)
  expect_identical(first$action, "retry")
  path <- file.path(root, "phenotype-make-computable", "target", "circe-first")
  saved <- .studyAgentSlashCirceLoadCheckpoint(path)
  expect_identical(saved$stage, "candidate_review")
  expect_true(file.exists(saved$candidate_csv))
  frame <- utils::read.csv(saved$candidate_csv, colClasses = "character", na.strings = character())
  frame$selected <- "yes"; frame$excluded <- "no"; frame$descendants <- "no"; frame$mapped <- "no"
  utils::write.csv(frame, saved$candidate_csv, row.names = FALSE, na = "")
  declined <- .studyAgentSlashCirceFirstWorkflow("target", "New users of Drug A", NULL, root, imports,
    ask_from(c("resume", "reviewed", "no")), function(x) FALSE, call_flow = call, set_dialogue_context = record_context)
  expect_identical(declined$action, "retry")
  expect_identical(.studyAgentSlashCirceLoadCheckpoint(path)$stage, "candidate_review")
  back <- structure(list(action = "back"), class = "workflow_navigation_signal")
  returned <- .studyAgentSlashCirceFirstWorkflow("target", "New users of Drug A", NULL, root, imports,
    ask_from(list(back)), function(x) inherits(x, "workflow_navigation_signal"), call_flow = call, set_dialogue_context = record_context)
  expect_identical(returned, back)
  expect_identical(.studyAgentSlashCirceLoadCheckpoint(path)$stage, "candidate_review")
  blocked <- .studyAgentSlashCirceFirstWorkflow("target", "New users of Drug A", NULL, root, imports,
    ask_from(c("resume", "reviewed", "approve policies")), function(x) FALSE, call_flow = call, set_dialogue_context = record_context)
  expect_identical(blocked$action, "retry")
  expect_identical(.studyAgentSlashCirceLoadCheckpoint(path)$stage, "technical_review")
  complete <- TRUE
  second <- .studyAgentSlashCirceFirstWorkflow("target", "New users of Drug A", NULL, root, imports,
    ask_from(c("resume", "approve expression", "defer")), function(x) FALSE, call_flow = call, set_dialogue_context = record_context)
  expect_identical(second$action, "handled")
  final <- .studyAgentSlashCirceLoadCheckpoint(path)
  expect_identical(final$stage, "approved")
  expect_identical(final$label, "Reviewed Drug A cohort")
  expect_identical(final$scope$narrative, "New users of Drug A")
  expect_identical(final$approved$clinical_review, "not_assessed")
  expect_identical(final$clinical_review$status, "not_assessed")
  expect_identical(final$clinical_review$expression_digest, expression_digest)
  expect_true(any(vapply(contexts, function(x) identical(x$coverage_status, "complete") && identical(x$technical_status, "passed"), logical(1))))
  expect_true(length(list.files(path, pattern = "^draft-circe[.]json$", recursive = TRUE)) >= 1L)
  expect_true(file.exists(file.path(dirname(attr(final, "checkpoint_path")), "approved-circe.json")))
  expect_true(file.exists(file.path(dirname(attr(final, "checkpoint_path")), "approved-concept-policies.json")))
  expect_true(file.exists(file.path(dirname(attr(final, "checkpoint_path")), "clinical-review.json")))
  expect_true(file.exists(file.path(dirname(attr(final, "checkpoint_path")), "approved-candidate-review.csv")))
  expect_identical(readBin(saved$candidate_csv, "raw", n = 100000L), readBin(file.path(dirname(attr(final, "checkpoint_path")), "approved-candidate-review.csv"), "raw", n = 100000L))
  expect_false(file.exists(file.path(dirname(attr(final, "checkpoint_path")), "strict-capr.R")))
  # A changed saved approval must never be imported on resume.
  final$approved$circe_expression$ConceptSets[[1]]$name <- "tampered"
  .studyAgentSlashCirceSaveCheckpoint(path, final)
  expect_error(.studyAgentSlashCirceFirstWorkflow("target", "New users of Drug A", NULL, root, imports,
    ask_from("resume"), function(x) FALSE, call_flow = call), "could not be revalidated")
  # A stale saved policy digest must stop before draft construction.
  final$stage <- "policy_approved"
  final$policy_approval$concept_policies_digest <- paste(rep("0", 64L), collapse = "")
  .studyAgentSlashCirceSaveCheckpoint(path, final)
  expect_error(.studyAgentSlashCirceFirstWorkflow("target", "New users of Drug A", NULL, root, imports,
    ask_from("resume"), function(x) FALSE, call_flow = call), "policy approval is stale")
})
