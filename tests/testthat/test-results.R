test_that("the results screen shows the chosen region and year", {
  runs <- list(`Test A` = example_run())
  shiny::testServer(results_server, args = list(runs = shiny::reactive(runs)), {
    session$setInputs(run = "Test A", region = "uae", year = "2026", partner = "india")
    expect_match(output$cards$html, "+10.00%", fixed = TRUE)
    expect_match(output$note$html, "Invented")
    expect_match(output$settings, "United Arab Emirates")
    saved <- read.csv(output$download)
    expect_equal(nrow(saved), nrow(example_run()$results))
    expect_equal(saved$Region[1], "United Arab Emirates")
  })
})

test_that("the comparison screen refuses to mix datasets", {
  runs <- list(A = example_run("A"), B = example_run("B", 20), C = example_run("C", dataset = "Other"))
  shiny::testServer(compare_server, args = list(runs = shiny::reactive(runs)), {
    session$setInputs(runs = c("A", "B"), region = "uae", measure = "gdp", year = "2026")
    expect_equal(rows()$percent[rows()$measure == "gdp" & rows()$year == 2026], c(10, 20))
    session$setInputs(runs = c("A", "C"))
    expect_error(rows())
    expect_match(as.character(output$mixed$html), "cannot be put side by side")
  })
})

test_that("the comparison screen copes when a chosen scenario is no longer there", {
  runs <- shiny::reactiveVal(list(A = example_run("A"), B = example_run("B", 20)))
  shiny::testServer(compare_server, args = list(runs = runs), {
    session$setInputs(runs = c("A", "B"), region = "uae", measure = "gdp", year = "2026")
    runs(list(B = example_run("B", 20)))
    session$flushReact()
    expect_equal(unique(rows()$series), "B")
    runs(list())
    session$flushReact()
    expect_error(rows(), "at least one")
  })
})

test_that("scenarios on earlier data are listed apart and can be run again", {
  runs <- list(Old = example_run("Old", dataset = "Before"), New = example_run("New"))
  expect_named(run_choices(runs, "Invented data"), c("Current data", "Earlier data: Before"))
  expect_equal(run_choices(runs["New"], "Invented data"), "New")
  expect_equal(first_runs(runs, "Invented data", 3), "New")
  expect_equal(first_runs(runs["Old"], "Invented data", 3), "Old")
  expect_length(first_runs(list(), "Invented data", 3), 0)
  started <- character()
  shiny::testServer(compare_server, args = list(
    runs = shiny::reactive(runs), current = "Invented data", again = function(run) started <<- c(started, run$name)), {
      session$setInputs(runs = c("Old", "New"))
      expect_match(as.character(output$mixed$html), "Run them again")
      session$setInputs(again = 1)
      session$setInputs(runs = "New")
      expect_error(output$mixed)
    })
  expect_equal(started, "Old")
})

test_that("the report button waits for scenarios on the same data", {
  runs <- list(Old = example_run("Old", dataset = "Before"), New = example_run("New"))
  user <- list(username = "sara", role = "analyst")
  shiny::testServer(reports_server, args = list(folder = tempdir(), user = user, runs = shiny::reactive(runs),
                                                current = "Invented data"), {
    session$setInputs(runs = c("Old", "New"))
    expect_match(as.character(output$make$html), "disabled")
    expect_match(as.character(output$mixed$html), "Remove them from the list")
    session$setInputs(runs = "New")
    expect_match(as.character(output$make$html), "download")
  })
})
