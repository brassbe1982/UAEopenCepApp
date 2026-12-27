GOOD <- "a long password 1"

test_that("only the right password signs in, and it is not stored as text", {
  folder <- new_folder()
  add_user(folder, "Sara", GOOD, "Sara A", "analyst")
  expect_equal(sign_in(folder, " sara ", GOOD), list(username = "sara", full_name = "Sara A", role = "analyst"))
  expect_null(sign_in(folder, "sara", "wrong"))
  expect_null(sign_in(folder, "nobody", GOOD))
  hash <- with_db(folder, function(db) db_get(db, "SELECT * FROM users"))$password_hash
  expect_match(hash, "^\\$7\\$")
  expect_no_match(hash, GOOD, fixed = TRUE)
  expect_error(add_user(folder, "sara", GOOD), "already exists")
  expect_error(add_user(folder, "omar", "short"), "at least 12")
})

test_that("an account locks after repeated failures, and a new password unlocks it", {
  folder <- new_folder()
  add_user(folder, "sara", GOOD)
  for (k in 1:5) expect_null(sign_in(folder, "sara", "wrong"))
  expect_error(sign_in(folder, "sara", GOOD), "Too many")
  Sys.sleep(1.1)
  set_password(folder, "sara", "another long one")
  expect_equal(sign_in(folder, "sara", "another long one")$username, "sara")
})

test_that("users who are switched off cannot sign in, and one administrator must stay", {
  folder <- new_folder()
  add_user(folder, "boss", GOOD, role = "admin")
  add_user(folder, "sara", GOOD)
  update_user(folder, "sara", "viewer", FALSE, "boss")
  expect_null(sign_in(folder, "sara", GOOD))
  expect_error(update_user(folder, "boss", "viewer", TRUE, "boss"), "administrator")
  expect_equal(sign_in(folder, "boss", GOOD)$role, "admin")
})

test_that("roles allow what they should", {
  allowed <- function(role) vapply(names(PERMISSIONS), function(p) can(list(role = role), p), logical(1))
  expect_equal(unname(allowed("admin")), c(TRUE, TRUE, TRUE))
  expect_equal(unname(allowed("analyst")), c(TRUE, TRUE, FALSE))
  expect_equal(unname(allowed("viewer")), c(FALSE, TRUE, FALSE))
  expect_equal(unname(allowed("guest")), c(FALSE, FALSE, FALSE))
  expect_false(can(NULL, "export"))
})

test_that("the users screen ignores people who are not administrators", {
  folder <- new_folder()
  add_user(folder, "boss", GOOD, role = "admin")
  press_add <- function(role) {
    shiny::testServer(users_server, args = list(folder = folder, user = list(username = "x", role = role)), {
      session$setInputs(username = "newone", full_name = "", role = "admin", password = GOOD, add = 1)
    })
    nrow(list_users(folder))
  }
  expect_equal(press_add("analyst"), 1)
  expect_equal(press_add("admin"), 2)
})

test_that("a change to a user ends the open session, and the activity is on record", {
  folder <- new_folder()
  add_user(folder, "boss", GOOD, role = "admin")
  add_user(folder, "sara", GOOD)
  before <- sign_in_state(folder, "sara")
  expect_identical(sign_in_state(folder, "sara"), before)
  update_user(folder, "sara", "viewer", TRUE, "boss")
  viewer <- sign_in_state(folder, "sara")
  expect_false(identical(viewer, before))
  set_password(folder, "sara", "another long password")
  expect_false(identical(sign_in_state(folder, "sara"), viewer))
  update_user(folder, "sara", "viewer", FALSE, "boss")
  expect_null(sign_in_state(folder, "sara"))
  seen <- list_activity(folder)
  expect_true(all(c("user added", "user changed", "password changed") %in% seen$action))
  expect_no_match(paste(unlist(seen), collapse = " "), "password 1|another long")
})

test_that("very long names and passwords are refused without a record", {
  folder <- new_folder()
  expect_null(sign_in(folder, strrep("a", 1e6), GOOD))
  expect_null(sign_in(folder, "sara", strrep("a", 1e6)))
  expect_equal(nrow(list_activity(folder)), 0)
})
