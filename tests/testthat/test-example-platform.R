test_that("the example platform runs a scenario in the background, without GTAP data", {
  skip_on_cran()
  folder <- withr::local_tempdir()
  expect_error(create_example_platform(dirname(folder)), "not empty")
  create_example_platform(folder)
  expect_equal(models_in(folder), "GETAB-D")
  expect_equal(list_groupings(folder)$dataset, "Invented economy, 3 regions, 4 sectors")
  withr::local_envvar(CEPA_DATABASE = "sqlite")
  add_user(folder, "sara", "a long pass phrase", "Sara", "admin")
  sara <- list(username = "sara", full_name = "Sara", role = "admin")
  expect_s3_class(run_app(folder), "shiny.appobj")

  page <- as.character(main_ui(sara, grouping_dataset(folder), 2025:2032, models_in(folder), has_source(folder)))
  expect_match(page, "Alba")
  expect_match(page, "Trade Agreement Impact Platform")
  expect_no_match(page, "Regions and sectors</a>")
  expect_no_match(page, "published tariff cuts of an agreement|estimates for the UAE")
  expect_match(model_about("GETAB-D", c(alba = "Alba")), "migrant workers in Alba")
  expect_match(model_about("GETAB-D"), "migrant workers in the UAE")

  start_job(folder, "Try", tariff_schedule("boreal", "alba", start = 2026), sara, model = "GETAB-D")
  for (i in 1:120) {
    if (list_jobs(folder)$status != "Running") break
    Sys.sleep(0.5)
  }
  expect_equal(list_jobs(folder)$status, "Finished")
  expect_length(load_runs(file.path(folder, "runs")), 3)
})
