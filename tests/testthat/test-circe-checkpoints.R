test_that("Circe checkpoints preserve older states and reject a corrupt latest revision", {
  root <- file.path(tempdir(), paste0("circe-checkpoints-", basename(tempfile())))
  first <- list(schema_version = "circe-shell-1", stage = "scope", value = "first")
  second <- list(schema_version = "circe-shell-1", stage = "review", value = "second")
  one <- .studyAgentSlashCirceSaveCheckpoint(root, first)
  two <- .studyAgentSlashCirceSaveCheckpoint(root, second)
  expect_false(identical(one, two))
  expect_identical(jsonlite::read_json(one)$value, "first")
  expect_identical(.studyAgentSlashCirceLoadCheckpoint(root)$value, "second")
  writeLines("bad", two)
  expect_error(.studyAgentSlashCirceLoadCheckpoint(root), "Latest Circe review checkpoint is invalid")
  expect_identical(jsonlite::read_json(one)$value, "first")
})

test_that("requirement ledger reflects explicit inputs without inferring values", {
  scope <- list(drug_term = "Drug A", condition_term = "Condition B", age_gte_years = 18L,
    age_basis = "event_year_minus_birth_year", drug_free_days = 180L, drug_free_rule = "overlaps",
    condition_start_days = -365L, condition_end_days = 0L, condition_placement = "entry_qualification",
    prior_observation_days = 365L, event_order = "first_qualifying", exit_offset_days = 30L, era_pad_days = 0L)
  items <- .studyAgentSlashCirceRequirements(scope)
  expect_length(items, 8L)
  expect_identical(items[[2]]$parameters$years, 18L)
  expect_identical(items[[3]]$parameters$days, 180L)
  expect_identical(items[[4]]$parameters$term, "Condition B")
  expect_true(all(vapply(items, function(item) identical(item$source, "user"), logical(1))))
  explanation <- .studyAgentSlashCirceExplainScope(scope)
  expect_match(explanation, "first qualifying")
  expect_match(explanation, "not exact birthday age")
  expect_match(explanation, "outside observation")
})
