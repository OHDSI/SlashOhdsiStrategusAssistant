# Synthetic timelines derived from the local 2026-12-22 round-trip experiment.
# `fixture_dir` must name this directory; no source archive is needed.
run_circe_first_fixtures <- function(fixture_dir) {
  required <- c("DBI", "duckdb", "CirceR", "Capr", "SqlRender", "jsonlite")
  missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Missing fixture dependencies: ", paste(missing, collapse = ", "))
  manifest <- jsonlite::fromJSON(file.path(fixture_dir, "manifest.json"), simplifyVector = FALSE)
  for (case in names(manifest$cases)) {
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
    tryCatch({
      statements <- c(
        "create table concept(concept_id bigint, invalid_reason varchar)",
        "insert into concept values (100001,NULL),(100002,NULL),(200001,NULL),(200002,NULL),(200003,NULL)",
        "create table concept_ancestor(ancestor_concept_id bigint, descendant_concept_id bigint)",
        "create table condition_occurrence(person_id bigint, condition_occurrence_id bigint, condition_concept_id bigint, visit_occurrence_id bigint, condition_start_date date, condition_end_date date)",
        "insert into condition_occurrence values (1,1,100001,NULL,'2021-01-01','2021-01-02'),(1,2,100001,NULL,'2021-02-01',NULL),(2,3,100001,NULL,'2021-05-01',NULL),(3,4,100001,NULL,'2019-01-01',NULL),(1,5,100002,11,'2021-01-01','2021-01-02'),(2,6,100002,12,'2021-01-02','2021-01-02'),(3,7,100002,13,'2021-01-02','2021-01-02'),(4,8,100002,NULL,'2021-01-10','2021-01-11')",
        "create table visit_occurrence(person_id bigint, visit_occurrence_id bigint, visit_concept_id bigint, visit_start_date date, visit_end_date date)",
        "insert into visit_occurrence values (1,11,200003,'2020-12-31','2021-01-01'),(2,12,200003,'2021-01-03','2021-01-04'),(3,13,200002,'2021-01-02','2021-01-04')",
        "create table observation_period(person_id bigint, observation_period_start_date date, observation_period_end_date date)",
        "insert into observation_period values (1,'2020-01-01','2021-12-31'),(2,'2020-01-01','2021-12-31'),(3,'2020-01-01','2021-12-31'),(4,'2020-01-01','2021-12-31')",
        "create table cohort(cohort_definition_id integer, subject_id bigint, cohort_start_date date, cohort_end_date date)"
      )
      for (statement in statements) DBI::dbExecute(con, statement)
      raw <- paste(readLines(file.path(fixture_dir, paste0(case, ".json")), warn = FALSE), collapse = "\n")
      expression <- CirceR::cohortExpressionFromJson(raw)
      sql <- CirceR::buildCohortQuery(expression, CirceR::createGenerateOptions(generateStats = FALSE))
      sql <- SqlRender::render(sql, cdm_database_schema = "main", vocabulary_database_schema = "main", results_database_schema = "main", target_database_schema = "main", target_cohort_table = "cohort", target_cohort_id = 1)
      sql <- SqlRender::translate(sql, targetDialect = "duckdb")
      for (statement in SqlRender::splitSql(sql)) {
        DBI::dbExecute(con, statement)
        if (grepl("INSERT INTO main.cohort ", statement, ignore.case = TRUE)) break
      }
      rows <- DBI::dbGetQuery(con, "select subject_id, cohort_start_date, cohort_end_date from cohort order by subject_id, cohort_start_date, cohort_end_date")
      actual <- lapply(seq_len(nrow(rows)), function(i) list(as.integer(rows$subject_id[i]), as.character(rows$cohort_start_date[i]), as.character(rows$cohort_end_date[i])))
      if (!identical(actual, manifest$cases[[case]]$expected_rows)) stop("Unexpected cohort rows for ", case)
    }, finally = DBI::dbDisconnect(con, shutdown = TRUE))
  }
  unsupported <- file.path(fixture_dir, "condition_type_exclude.json")
  raw <- paste(readLines(unsupported, warn = FALSE), collapse = "\n")
  sql <- CirceR::buildCohortQuery(CirceR::cohortExpressionFromJson(raw), CirceR::createGenerateOptions(generateStats = FALSE))
  if (!is.character(sql) || !nzchar(sql)) stop("Circe SQL generation failed for TypeExclude")
  error <- tryCatch({ Capr::jsonToCapr(unsupported, mode = "strict"); NULL }, error = identity)
  if (is.null(error) || !grepl("ConditionTypeExclude", conditionMessage(error), fixed = TRUE)) {
    stop("Expected explicit strict Capr ConditionTypeExclude failure")
  }
  invisible(TRUE)
}
