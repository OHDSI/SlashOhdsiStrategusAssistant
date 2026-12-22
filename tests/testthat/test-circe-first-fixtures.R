test_that("synthetic Circe expressions generate the expected cohort rows", {
  for (pkg in c("DBI", "duckdb", "CirceR", "Capr", "SqlRender", "jsonlite")) {
    skip_if_not_installed(pkg)
  }
  fixture_dir <- testthat::test_path("..", "fixtures", "circe_first")
  env <- new.env(parent = baseenv())
  sys.source(file.path(fixture_dir, "run_synthetic.R"), envir = env)
  expect_true(env$run_circe_first_fixtures(fixture_dir))
  sys.source(file.path(fixture_dir, "run_combined.R"), envir = env)
  expect_true(env$run_combined_circe_fixture(fixture_dir))
  sys.source(file.path(fixture_dir, "run_policy_flags.R"), envir = env)
  expect_true(env$run_circe_policy_fixtures(fixture_dir))
})
