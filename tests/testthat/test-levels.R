sara <- list(username = "sara", role = "analyst")

level_dataset <- function() {
  sets <- list(reg = c("uae", "india"), comm = c("c_food", "c_business"), acts = c("a_food", "a_business"))
  list(name = "Invented data", sets = sets, labels = c(uae = "UAE"), fdi = array(1, c(2, 2, 2), list(sets$acts, sets$reg, sets$reg)))
}

both_ways <- function() rbind(tariff_schedule("uae", "india", "c_food", start = 2025),
                              tariff_schedule("india", "uae", "c_food", start = 2025))

# Invented runs in which each level has `up` percent more of everything
level_runs <- function(up = c(1, 2, 3, 4)) {
  schedules <- agreement_levels(both_ways(), level_dataset(), 2, 3, 21, phase_in = 2)
  runs <- lapply(1:4, function(k) {
    run <- example_run(paste0("Test, S", k), up[k])
    run$years <- 2024:2026
    run$schedules <- schedules[[k]]
    run$link <- fdi_link()
    r <- run$results[run$results$measure != "tariff_revenue", ]
    r$item[r$item == "food"] <- "c_food"
    r$item[r$item == "cars"] <- "c_business"
    before <- transform(r[r$year == 2025, ], year = 2024, policy = baseline)
    duty <- expand.grid(year = 2025:2026, region = c("uae", "india"), stringsAsFactors = FALSE)
    duty <- data.frame(measure = "tariff_revenue", duty, item = "", partner = "", baseline = 10, policy = 5)
    run$results <- UAEopenCepa:::with_change(rbind(before[1:7], r[1:7], duty[names(r)[1:7]]))
    run$fdi <- data.frame(year = 2025:2026, sector = "a_food", investor = "india", host = "uae",
                          baseline = 100, market = 1, tariff = 0, measures = if (k == 4) 21 else 0)
    run
  })
  setNames(runs, vapply(runs, `[[`, "", "name"))
}

test_that("the screen shows the levels and starts only the missing ones", {
  folder <- withr::local_tempdir()
  asked <- list()
  local_mocked_bindings(start_parts = function(folder, name, parts, ...) asked[[name]] <<- vapply(parts, `[[`, "", "name"),
                        record = function(...) NULL)
  args <- list(folder = folder, user = sara, dataset = level_dataset(), years = 2025:2035,
               runs = shiny::reactive(level_runs()), projects = shiny::reactive(data.frame(id = 1L, name = "P")))
  shiny::testServer(levels_server, args = args, {
    session$setInputs(set = "Test", region = "uae", measure = "gdp", year = "2026", source = "Test, S1")
    expect_match(output$verdict$html, "All 10 checks passed")
    # The same sizes again: every level is there
    session$setInputs(name = "New", goods = 2, services = 3, investment = 21, start = "2025", phase_in = 2, project = "none", run = 1)
    expect_length(asked, 0)
    session$setInputs(services = 4, run = 2)
  })
  expect_equal(unname(unlist(asked)), c("New, S3 plus services", "New, S4 plus investment"))
})

test_that("a guest cannot run levels", {
  expect_error(run_levels(tempdir(), "A", both_ways(), "x", list(role = "guest"), level_dataset(), 2025:2035, list(),
                            2, 3, 21, 2025, 2), "cannot run")
})
