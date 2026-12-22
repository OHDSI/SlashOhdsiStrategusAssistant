test_that("candidate review requires explicit policy choices and protects frozen rows", {
  lanes <- list(
    list(domain = "Drug", concept_set_name = "Drug A", candidates = list(list(conceptId = 11L, conceptName = "=formula", domainId = "Drug", vocabularyId = "X", standardConcept = "S"))),
    list(domain = "Condition", concept_set_name = "Condition B", candidates = list(list(conceptId = 22L, conceptName = "Condition", domainId = "Condition", vocabularyId = "Y", standardConcept = "S")))
  )
  frame <- .studyAgentSlashCirceCandidateFrame(lanes)
  expect_identical(frame$concept_name[[1]], "'=formula")
  file <- tempfile(fileext = ".csv")
  utils::write.csv(frame, file, row.names = FALSE, na = "")
  expect_error(.studyAgentSlashCirceReadPolicies(file, lanes), "at least one")
  frame$selected <- "yes"
  utils::write.csv(frame, file, row.names = FALSE, na = "")
  expect_error(.studyAgentSlashCirceReadPolicies(file, lanes), "explicit yes or no")
  frame$excluded <- "no"; frame$descendants <- "yes"; frame$mapped <- "no"
  utils::write.csv(frame, file, row.names = FALSE, na = "")
  policies <- .studyAgentSlashCirceReadPolicies(file, lanes)
  expect_identical(policies$sets[[1]]$items[[1]]$include_descendants, TRUE)
  expect_identical(policies$sets[[1]]$items[[1]]$include_mapped, FALSE)
  frame$concept_id[[1]] <- "999"
  utils::write.csv(frame, file, row.names = FALSE, na = "")
  expect_error(.studyAgentSlashCirceReadPolicies(file, lanes), "Frozen candidate fields")
})
