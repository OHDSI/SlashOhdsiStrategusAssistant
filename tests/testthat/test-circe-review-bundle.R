test_that("Circe review revisions preserve exact bytes and refuse replacement", {
  bytes <- charToRaw(paste0('{ "contract_version":"circe-review-1", "action":"assess_review",',
    ' "snapshot":{"contract_version":"circe-review-1","canonicalization_version":"study-agent-json-1",',
    '"scope":{},"concept_policies":{"sets":[]},"circe_expression":{"CensorWindow":{},"InclusionRules":[]}},',
    '"attestations":[] }\n'))
  directory <- file.path(tempdir(), paste0("circe-bundle-", basename(tempfile())))
  saved <- .studyAgentSlashCirceSaveBundle(directory, bytes)
  expect_true(file.exists(saved))
  expect_identical(.studyAgentSlashCirceReadBundle(directory), bytes)
  expect_error(.studyAgentSlashCirceSaveBundle(directory, bytes), "already exist")
  expect_identical(.studyAgentSlashCirceReadBundle(directory), bytes)
  writeBin(charToRaw("not json"), saved)
  expect_error(.studyAgentSlashCirceReadBundle(directory), "valid JSON")
})

test_that("Circe review bundles reject incomplete or incompatible envelopes", {
  base <- '{"contract_version":"circe-review-1","action":"assess_review","snapshot":{"contract_version":"circe-review-1","canonicalization_version":"study-agent-json-1","scope":{},"concept_policies":{},"circe_expression":{}},"attestations":[]}'
  expect_silent(.studyAgentSlashCirceCheckBundle(charToRaw(base)))
  expect_error(.studyAgentSlashCirceCheckBundle(charToRaw(sub("circe-review-1", "unknown", base))), "Unsupported")
  expect_error(.studyAgentSlashCirceCheckBundle(charToRaw(sub('"attestations":\\[\\]', '"attestations":{}', base))), "Unsupported")
  expect_error(.studyAgentSlashCirceCheckBundle(raw()), "nonempty")
})
