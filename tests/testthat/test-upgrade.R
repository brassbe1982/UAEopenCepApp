test_that("users and their own scenarios come from the newest earlier version, once", {
  root <- new_folder()
  at <- function(v) file.path(root, paste0("cepa-platform-", v), "platform")
  for (v in c("0.3.0", "0.9.0", "0.10.0", "0.11.0")) dir.create(at(v), recursive = TRUE)
  withr::with_envvar(c(CEPA_DATABASE = "sqlite"), {
    for (v in c("0.3.0", "0.9.0", "0.11.0")) add_user(at(v), paste0("user.", v), "a long password")
  })
  mine <- example_run("Mine")
  mine$user <- "sara"
  save_run(mine, file.path(at("0.9.0"), "runs"))
  save_run(example_run("Example"), file.path(at("0.9.0"), "runs"))
  dir.create(file.path(at("0.9.0"), "groupings", "gulf", "gdyn"), recursive = TRUE)
  writeLines("x", file.path(at("0.9.0"), "groupings", "gulf", "gdyn", "dataset.rds"))

  expect_message(bring_from_earlier_version(at("0.10.0")), "1 of their scenarios from cepa-platform-0.9.0")
  expect_equal(list_users(at("0.10.0"))$username, "user.0.9.0")
  expect_named(load_runs(file.path(at("0.10.0"), "runs")), "Mine")
  expect_true(file.exists(file.path(at("0.10.0"), "groupings", "gulf", "gdyn", "dataset.rds")))
  expect_false(bring_from_earlier_version(at("0.10.0")))
  expect_length(load_runs(file.path(at("0.9.0"), "runs")), 2)
})
