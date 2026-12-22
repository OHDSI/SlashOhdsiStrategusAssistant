run_combined_circe_fixture <- function(fixture_dir) {
con <- DBI::dbConnect(duckdb::duckdb(), dbdir=":memory:")
on.exit(DBI::dbDisconnect(con, shutdown=TRUE))
statements <- c(
"create table concept(concept_id bigint, invalid_reason varchar)",
"insert into concept values (300001,NULL),(300002,NULL)",
"create table concept_ancestor(ancestor_concept_id bigint, descendant_concept_id bigint)",
"create table person(person_id bigint, year_of_birth integer)",
"insert into person values (1,1980),(2,1980),(3,1980),(4,2004),(5,2003),(6,1980),(7,1980),(8,1980),(9,1980),(10,1980),(11,1980),(12,1980)",
"create table condition_occurrence(person_id bigint, condition_occurrence_id bigint, condition_concept_id bigint, visit_occurrence_id bigint, condition_start_date date, condition_end_date date)",
"insert into condition_occurrence values (1,1,300002,NULL,'2020-06-01',NULL),(2,2,300002,NULL,'2020-06-01',NULL),(3,3,300002,NULL,'2019-12-01',NULL),(4,4,300002,NULL,'2020-06-01',NULL),(5,5,300002,NULL,'2020-06-01',NULL),(6,6,300002,NULL,'2020-06-01',NULL),(7,7,300002,NULL,'2020-06-01',NULL),(8,8,300002,NULL,'2020-06-01',NULL),(9,9,300002,NULL,'2020-01-02',NULL),(10,10,300002,NULL,'2020-01-01',NULL),(11,11,300002,NULL,'2020-06-01',NULL),(12,12,300002,NULL,'2020-06-01',NULL)",
"create table drug_exposure(person_id bigint, drug_exposure_id bigint, drug_concept_id bigint, visit_occurrence_id bigint, days_supply integer, quantity integer, refills integer, drug_exposure_start_date date, drug_exposure_end_date date)",
"insert into drug_exposure select i, i, 300001, NULL, 30, 1, 0, '2021-01-01', '2021-01-30' from range(1,13) t(i)",
"insert into drug_exposure values (2,20,300001,NULL,30,1,0,'2019-01-01','2020-12-15'),(6,21,300001,NULL,30,1,0,'2020-01-01','2020-01-30'),(7,22,300001,NULL,30,1,0,'2019-01-01','2020-07-05'),(8,23,300001,NULL,30,1,0,'2019-01-01','2020-07-04')",
"create table observation_period(person_id bigint, observation_period_start_date date, observation_period_end_date date)",
"insert into observation_period select i,'2018-01-01','2022-12-31' from range(1,11) t(i)",
"insert into observation_period values (11,'2020-01-02','2022-12-31'),(12,'2020-01-03','2022-12-31')",
"create table cohort(cohort_definition_id integer, subject_id bigint, cohort_start_date date, cohort_end_date date)"
)
for (statement in statements) DBI::dbExecute(con,statement)
raw <- paste(readLines(file.path(fixture_dir, "drug_condition_age.json"), warn=FALSE), collapse="\n")
expression <- CirceR::cohortExpressionFromJson(raw)
sql <- CirceR::buildCohortQuery(expression, CirceR::createGenerateOptions(generateStats=FALSE))
sql <- SqlRender::render(sql,cdm_database_schema='main',vocabulary_database_schema='main',results_database_schema='main',target_database_schema='main',target_cohort_table='cohort',target_cohort_id=1)
sql <- SqlRender::translate(sql,targetDialect='duckdb')
for (statement in SqlRender::splitSql(sql)) { DBI::dbExecute(con,statement); if (grepl('INSERT INTO main.cohort ',statement,ignore.case=TRUE)) break }
rows <- DBI::dbGetQuery(con,'select subject_id,cohort_start_date,cohort_end_date from cohort order by subject_id,cohort_start_date')
expected <- c(1L, 5L, 6L, 8L, 9L, 11L)
if (!identical(as.integer(rows$subject_id), expected)) stop("Unexpected combined fixture subjects")
if (!all(as.character(rows$cohort_start_date) == "2021-01-01") ||
    !all(as.character(rows$cohort_end_date) == "2021-01-31")) stop("Unexpected combined fixture dates")
invisible(TRUE)
}
