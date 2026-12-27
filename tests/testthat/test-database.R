test_that("values are numbered for PostgreSQL and the kind of database is checked", {
  expect_equal(number_places(NULL, "SELECT a FROM b WHERE c = ? AND d >= ?"), "SELECT a FROM b WHERE c = $1 AND d >= $2")
  expect_equal(number_places(NULL, "SELECT 1"), "SELECT 1")
  withr::local_envvar(CEPA_DATABASE = "oracle")
  expect_error(with_db(tempdir(), identity), "CEPA_DATABASE must be")
})

test_that("a database that cannot be reached gives a clear message", {
  skip_if_not_installed("RPostgres")
  withr::local_envvar(CEPA_DATABASE = "postgresql", PGHOST = "127.0.0.1", PGPORT = "1", PGCONNECT_TIMEOUT = "2")
  expect_error(with_db(tempdir(), identity), "PostgreSQL database cannot be reached")
})

test_that("users and projects move from the file to an empty PostgreSQL database", {
  skip_if_not(uses_postgres(), "CEPA_DATABASE is not postgresql")
  folder <- new_folder()
  boss <- list(username = "boss", role = "admin")
  withr::with_envvar(c(CEPA_DATABASE = "sqlite"), {
    add_user(folder, "boss", "a long password", role = "admin")
    add_user(folder, "sara", "a long password")
    save_project(folder, boss, name = "One", members = "sara")
    id <- save_project(folder, boss, name = "Zwölf", members = "sara")
    assign_scenarios(folder, boss, id, "Mine")
    old <- list(list_users(folder), list_projects(folder, boss), scenario_projects(folder))
  })
  expect_message(create_first_admin(folder), "Copied 2 users and 2 projects")
  expect_equal(list(list_users(folder), list_projects(folder, boss), scenario_projects(folder)), old)
  expect_equal(sign_in(folder, "sara", "a long password")$username, "sara")
  expect_equal(project_members(folder, id), "sara")
  expect_gt(save_project(folder, boss, name = "New"), id)
  expect_false(create_first_admin(folder))
})

test_that("names do not depend on capital letters, and a change is noticed", {
  folder <- new_folder()
  boss <- list(username = "boss", role = "admin")
  add_user(folder, "boss", "a long password", role = "admin")
  before <- accounts_state(folder)
  Sys.sleep(1.1)
  id <- save_project(folder, boss, name = "Trade")
  expect_false(identical(accounts_state(folder), before))
  expect_error(save_project(folder, boss, name = "TRADE"), "already a project")
  place_scenario(folder, boss, "Mine", id)
  place_scenario(folder, boss, "MINE", id)
  expect_equal(scenario_projects(folder)$scenario, "MINE")
  # Text from users is never read as SQL
  save_project(folder, boss, name = "'); DROP TABLE users; --")
  expect_equal(nrow(list_users(folder)), 1)
})
