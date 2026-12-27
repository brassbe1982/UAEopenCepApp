sara <- list(username = "sara", role = "analyst")

small_dataset <- list(sets = list(reg = c("uae", "india"), comm = c("food", "cars")), labels = c(uae = "UAE"),
                      tariff = array(c(5, 0), c(2, 2, 2), list(c("food", "cars"), c("uae", "india"), c("uae", "india"))))

# A job folder as start_job() leaves it, with this R process as the worker
fake_job <- function(folder, id, name = id, pid = Sys.getpid(), files = character()) {
  path <- file.path(folder, "jobs", id)
  dir.create(path, recursive = TRUE)
  process <- ps::ps_handle()
  saveRDS(list(id = id, name = name, user = "sara", created = Sys.time(), pid = pid,
               started = ps::ps_create_time(process)), file.path(path, "job.rds"))
  for (f in files) writeLines("0.5", file.path(path, f))
}

test_that("each state of a job is recognised", {
  folder <- new_folder()
  expect_equal(nrow(list_jobs(folder)), 0)
  fake_job(folder, "1", files = "progress.txt")
  fake_job(folder, "2", files = "finished")
  fake_job(folder, "3", files = "error.txt")
  fake_job(folder, "4", files = "cancelled")
  fake_job(folder, "5", pid = 999999L)
  jobs <- list_jobs(folder)
  expect_equal(jobs$status[order(jobs$id)], c("Running", "Finished", "Failed", "Cancelled", "Stopped"))
  expect_equal(jobs$progress[jobs$id == "1"], 0.5)
})

test_that("a third run at once and a repeated name are refused", {
  folder <- new_folder()
  fake_job(folder, "1", "First")
  expect_error(start_job(folder, "first", NULL, sara), "already a scenario")
  save_run(example_run("Saved A"), file.path(folder, "runs"))
  expect_error(start_job(folder, "Saved A", NULL, sara), "already a scenario")
  expect_error(start_job(folder, "saved-a", NULL, sara), "already a scenario")
  expect_error(start_job(folder, "=1+1", NULL, sara), "letter or a digit")
  fake_job(folder, "2", "Second")
  expect_error(start_job(folder, "Third", NULL, sara), "already running")
})

test_that("the scenario screen builds the cuts and refuses bad ones", {
  folder <- new_folder()
  args <- list(folder = folder, user = sara,
               dataset = small_dataset, years = 2015:2035)
  shiny::testServer(scenario_server, args = args, {
    session$setInputs(measure = "tariff", exporter = "uae", importer = "india", both = TRUE,
                      products = NULL, cut = 50, start = "2022", phase_in = 2, add = 1)
    s <- do.call(rbind, changes())
    expect_equal(s$cut, c(0.25, 0.5, 0.25, 0.5))
    expect_equal(unique(s$importer), c("india", "uae"))
    session$setInputs(add = 2)  # the same cut again
    expect_length(changes(), 2)
    session$setInputs(both = FALSE, products = "food", start = "2035", add = 3)  # ends in 2036
    expect_length(changes(), 2)
    session$setInputs(measure = "trade_cost", cut = 3, start = "2022", add = 4)
    expect_equal(changes()[[3]]$cut, c(1.5, 3))
    session$setInputs(changes_rows_selected = 1, remove = 1)
    expect_length(changes(), 2)
  })
})

test_that("a guest who calls the run button cannot start a run", {
  folder <- new_folder()
  shiny::testServer(scenario_server, args = list(folder = folder, user = list(username = "g", role = "guest"),
                                                 dataset = small_dataset, years = 2015:2035), {
    session$setInputs(measure = "tariff", exporter = "uae", importer = "india", both = FALSE,
                      cut = 50, start = "2022", phase_in = 2, add = 1, name = "Try", run = 1)
  })
  expect_false(dir.exists(file.path(folder, "jobs")))
})

test_that("an earlier scenario can be copied into a new one", {
  folder <- new_folder()
  old <- example_run("Old")
  old$schedules <- rbind(tariff_schedule("uae", "india", start = 2024, phase_in = 3),
                         tariff_schedule("india", "uae", c("food", "cars"), 0.5, 2024, 2),
                         trade_cost_schedule("india", "uae", "food", 2, 2025))
  shiny::testServer(scenario_server, args = list(folder = folder, user = sara, dataset = small_dataset,
                                                 years = 2015:2035, runs = shiny::reactive(list(Old = old))), {
    session$setInputs(measure = "tariff", source = "Old", copy = 1)
    expect_length(changes(), 3)
    back <- do.call(rbind, changes())
    key <- function(s) sort(do.call(paste, s))
    expect_equal(key(back), key(old$schedules))
  })

  # A scenario from a version with other regions says which one is gone
  old$schedules <- tariff_schedule("uae", "gcc", start = 2024)
  old$labels <- c(gcc = "Other GCC")
  expect_warning(shiny::testServer(scenario_server, args = list(
    folder = folder, user = sara, dataset = small_dataset, years = 2015:2035, runs = shiny::reactive(list(Old = old))), {
    session$setInputs(measure = "tariff", source = "Old", copy = 1)
    expect_length(changes(), 0)
  }), NA)
})
