# Synthetic terminology rows exercise the policy flags in generated Circe SQL.
run_circe_policy_fixtures <- function(fixture_dir) {
  input <- jsonlite::fromJSON(file.path(fixture_dir, "drug_condition_age.json"), simplifyVector = FALSE)
  for (scenario in c("root", "descendants", "mapped", "excluded")) {
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
    tryCatch({
      statements <- c(
        "create table concept(concept_id bigint, invalid_reason varchar)",
        "insert into concept values (300001,NULL),(300002,NULL),(300003,NULL),(300004,NULL)",
        "create table concept_ancestor(ancestor_concept_id bigint, descendant_concept_id bigint)",
        "insert into concept_ancestor values (300001,300003)",
        "create table concept_relationship(concept_id_1 bigint, concept_id_2 bigint, relationship_id varchar, invalid_reason varchar)",
        "insert into concept_relationship values (300004,300001,'Maps to',NULL)",
        "create table person(person_id bigint, year_of_birth integer)",
        "insert into person values (1,1980),(2,1980),(3,1980)",
        "create table condition_occurrence(person_id bigint, condition_occurrence_id bigint, condition_concept_id bigint, visit_occurrence_id bigint, condition_start_date date, condition_end_date date)",
        "insert into condition_occurrence values (1,1,300002,NULL,'2020-06-01',NULL),(2,2,300002,NULL,'2020-06-01',NULL),(3,3,300002,NULL,'2020-06-01',NULL)",
        "create table drug_exposure(person_id bigint, drug_exposure_id bigint, drug_concept_id bigint, visit_occurrence_id bigint, days_supply integer, quantity integer, refills integer, drug_exposure_start_date date, drug_exposure_end_date date)",
        "insert into drug_exposure values (1,1,300001,NULL,30,1,0,'2021-01-01','2021-01-30'),(2,2,300003,NULL,30,1,0,'2021-01-01','2021-01-30'),(3,3,300004,NULL,30,1,0,'2021-01-01','2021-01-30')",
        "create table observation_period(person_id bigint, observation_period_start_date date, observation_period_end_date date)",
        "insert into observation_period values (1,'2018-01-01','2022-12-31'),(2,'2018-01-01','2022-12-31'),(3,'2018-01-01','2022-12-31')",
        "create table cohort(cohort_definition_id integer, subject_id bigint, cohort_start_date date, cohort_end_date date)"
      )
      for (statement in statements) DBI::dbExecute(con, statement)
      expr <- input
      item <- expr$ConceptSets[[1]]$expression$items[[1]]
      item$includeDescendants <- scenario %in% c("descendants", "excluded")
      item$includeMapped <- identical(scenario, "mapped")
      expr$ConceptSets[[1]]$expression$items[[1]] <- item
      if (identical(scenario, "excluded")) {
        excluded <- item
        excluded$concept$CONCEPT_ID <- 300003L
        excluded$isExcluded <- TRUE
        excluded$includeDescendants <- FALSE
        excluded$includeMapped <- FALSE
        expr$ConceptSets[[1]]$expression$items[[2]] <- excluded
      }
      json <- as.character(jsonlite::toJSON(expr, auto_unbox = TRUE, digits = 22))
      sql <- CirceR::buildCohortQuery(CirceR::cohortExpressionFromJson(json), CirceR::createGenerateOptions(generateStats = FALSE))
      sql <- SqlRender::render(sql, cdm_database_schema = "main", vocabulary_database_schema = "main", results_database_schema = "main", target_database_schema = "main", target_cohort_table = "cohort", target_cohort_id = 1)
      sql <- SqlRender::translate(sql, targetDialect = "duckdb")
      for (statement in SqlRender::splitSql(sql)) {
        DBI::dbExecute(con, statement)
        if (grepl("INSERT INTO main.cohort ", statement, ignore.case = TRUE)) break
      }
      rows <- DBI::dbGetQuery(con, "select subject_id from cohort order by subject_id")
      expected <- switch(scenario, root = 1L, descendants = c(1L, 2L), mapped = c(1L, 3L), excluded = 1L)
      if (!identical(as.integer(rows$subject_id), expected)) stop("Unexpected policy fixture subjects: ", scenario)
    }, finally = DBI::dbDisconnect(con, shutdown = TRUE))
  }
  invisible(TRUE)
}
