test_that("GETAB-D is offered only when its data is there, and never first", {
  folder <- withr::local_tempdir()
  for (f in c("", "gdyn", "getab-d")) {
    dir.create(file.path(folder, "model", f), recursive = TRUE, showWarnings = FALSE)
    file.create(file.path(folder, "model", f, c("dataset.rds", "baseline.rds")))
  }
  expect_equal(models_in(folder), c("GTAP-RD", "GDyn", "GETAB-D"))
  expect_equal(unname(model_choices(models_in(folder)))[1], "GTAP-RD")
  unlink(file.path(folder, "model", "getab-d", "baseline.rds"))
  expect_equal(models_in(folder), c("GTAP-RD", "GDyn"))
})

test_that("other rules are refused, and a range takes three solutions", {
  data <- list(model = "GETAB-D", sets = list(reg = c("uae", "india")))
  expect_error(UAEopenCepa:::check_closure(closure_choice(labour = "uae"), data, list(paths = 1)), "its own rules")
  expect_silent(UAEopenCepa:::check_closure(closure_choice(), data, list()))
  expect_equal(closure_input(list(model = "GETAB-D", closure_labour = "uae")), closure_choice())
  expect_equal(solutions_needed(data, NULL, 2015:2035, fdi_link()), 1)
  expect_equal(solutions_needed(data, NULL, 2015:2035, fdi_link(), range = TRUE), 3)
  expect_error(add_range(list(), list(model = "GDyn")), "Only GETAB-D")
})

test_that("the scenario screen asks for a range with GETAB-D only", {
  folder <- withr::local_tempdir()
  asked <- NULL
  local_mocked_bindings(start_job = function(...) asked <<- list(...), record = function(...) NULL)
  data <- list(sets = list(reg = c("uae", "india"), comm = c("food", "cars")), labels = c(uae = "UAE"),
               tariff = array(5, c(2, 2, 2), list(c("food", "cars"), c("uae", "india"), c("uae", "india"))))
  shiny::testServer(scenario_server, args = list(folder = folder, user = list(username = "sara", role = "analyst"),
                                                 dataset = data, years = 2015:2035,
                                                 projects = shiny::reactive(data.frame(id = 1L, name = "P"))), {
    go <- function(n, ...) {
      session$setInputs(measure = "tariff", exporter = "uae", importer = "india", both = FALSE,
                        cut = 50, start = "2022", phase_in = 2, add = n)
      session$setInputs(name = paste("Run", n), project = "none", ..., run = n)
      asked
    }
    expect_false(go(1, model = "GDyn", range = TRUE)$range)
    expect_true(go(2, model = "GETAB-D", closure_labour = "uae")$range)
    expect_equal(asked[[7]], "GETAB-D")
    expect_equal(asked[[9]], closure_choice())
    expect_false(go(3, range = FALSE)$range)
  })
})

# An invented run with the measures that only GETAB-D has
example_getabd_run <- function(name = "C") {
  run <- example_run(name, 5)
  run$model <- "GETAB-D"
  run$fdi <- data.frame(year = 2025:2026, sector = "all", investor = "india", host = "uae", baseline = 100, model = c(1, 4))
  own <- expand.grid(year = 2025:2026, measure = c("gdp_per_person", "nationals_income", "population", "migrant_workers"),
                     stringsAsFactors = FALSE)
  own <- data.frame(own, region = "uae", item = "", partner = "", baseline = 100, policy = 102)
  run$results <- rbind(run$results, UAEopenCepa:::with_change(own[names(run$results)[1:7]]))
  run$range <- data.frame(measure = "gdp", year = 2025:2026, region = "uae", weaker = 3, used = 5, stronger = 8)
  run
}

test_that("the screens show a GETAB-D run", {
  runs <- list(C = example_getabd_run())
  shiny::testServer(results_server, args = list(runs = shiny::reactive(runs)), {
    session$setInputs(run = "C", region = "uae", year = "2026")
    expect_match(output$cards$html, "Real income of nationals")
    expect_match(output$responses$html, "How far the results depend")
    expect_match(output$range, "Stronger responses")
    session$setInputs(region = "india")
    expect_no_match(output$cards$html, "Migrant workers")
    expect_null(output$responses)
  })
  shiny::testServer(fdi_server, args = list(runs = shiny::reactive(runs)), {
    session$setInputs(run = "C", region = "uae", side = "host", year = "2026", partner = "")
    expect_match(output$partners, "Baseline")
    expect_equal(fdi_totals(run(), "uae", "host", 2026)$change, 4)
    expect_error(output$sectors, "by country, not by sector")
  })
})

# ---- With GTAP's files ------------------------------------------------------------------

# Three regions and three sectors, or oil and gas together with other goods
