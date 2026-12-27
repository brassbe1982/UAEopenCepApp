test_that("GTAP-RD is the default, and GDyn is offered only when its data is there", {
  folder <- withr::local_tempdir()
  expect_equal(models_in(folder), "GTAP-RD")
  dir.create(file.path(folder, "model", "gdyn"), recursive = TRUE)
  file.create(file.path(folder, "model", "gdyn", "dataset.rds"))
  expect_equal(models_in(folder), "GTAP-RD")
  file.create(file.path(folder, "model", "gdyn", "baseline.rds"))
  expect_equal(models_in(folder), c("GTAP-RD", "GDyn"))
  expect_equal(unname(model_choices(models_in(folder)))[1], "GTAP-RD")
  expect_equal(model_file("x", "GTAP-RD", "dataset.rds"), file.path("x", "model", "dataset.rds"))
  expect_error(model_file("x", "../other", "dataset.rds"), "Unknown model")
  # Saved before there was a choice
  expect_equal(model_name(list()), "GTAP-RD")
})

test_that("a run is refused when the platform has no data for its model", {
  folder <- withr::local_tempdir()
  expect_error(start_job(folder, "Try", NULL, list(username = "sara", role = "analyst"), model = "GDyn"), "no data for the model")
  run <- example_run()
  run$model <- "GDyn"
  data <- list(name = "Invented data", sets = list(reg = c("uae", "india"), comm = c("food", "cars")), tariff = NULL)
  expect_error(run_again(folder, list(username = "sara", role = "analyst"), data, 2025:2026, run), "no data for the model")
})

test_that("the scenario screen starts the chosen model", {
  folder <- withr::local_tempdir()
  asked <- NULL
  local_mocked_bindings(start_job = function(...) asked <<- list(...), record = function(...) NULL)
  data <- list(sets = list(reg = c("uae", "india"), comm = c("food", "cars")), labels = c(uae = "UAE"),
               tariff = array(5, c(2, 2, 2), list(c("food", "cars"), c("uae", "india"), c("uae", "india"))))
  shiny::testServer(scenario_server, args = list(folder = folder, user = list(username = "sara", role = "analyst"),
                                                 dataset = data, years = 2015:2035,
                                                 projects = shiny::reactive(data.frame(id = 1L, name = "P"))), {
    add <- function(n) session$setInputs(measure = "tariff", exporter = "uae", importer = "india", both = FALSE,
                                         cut = 50, start = "2022", phase_in = 2, add = n)
    add(1)
    session$setInputs(name = "One", project = "none", run = 1)
    expect_equal(asked[[7]], "GTAP-RD")
    add(2)
    session$setInputs(name = "Two", model = "GDyn", run = 2)
    expect_equal(asked[[7]], "GDyn")
  })
})

both_models <- function() {
  runs <- list(A = example_run("A"), B = example_run("B", 20))
  runs$B$model <- "GDyn"
  owned <- data.frame(measure = "foreign_owned", year = 2025:2026, region = "uae", item = "", partner = "", baseline = 100, policy = 103)
  runs$B$results <- rbind(runs$B$results, UAEopenCepa:::with_change(owned))
  runs
}

test_that("scenarios of the two models can be compared, and each is named", {
  runs <- both_models()
  expect_equal(series_names(runs), c("A [GTAP-RD]", "B [GDyn]"))
  expect_equal(series_names(runs["A"]), "A")
  names(runs)[2] <- "B, GDyn"
  expect_equal(series_names(runs), c("A [GTAP-RD]", "B, GDyn"))
  names(runs)[2] <- "B"
  shiny::testServer(compare_server, args = list(runs = shiny::reactive(runs)), {
    session$setInputs(runs = c("A", "B"), region = "uae", measure = "foreign_owned", year = "2026")
    expect_equal(rows()$percent[rows()$measure == "gdp" & rows()$year == 2026], c(10, 20))
    expect_match(output$note$html, "two models")
    expect_match(output$table, "B [GDyn]", fixed = TRUE)
  })
})
