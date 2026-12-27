person <- function(name, role) list(username = name, role = role)

project_folder <- function(env = parent.frame()) {
  folder <- new_folder(env)
  for (u in list(c("boss", "admin"), c("sara", "analyst"), c("omar", "analyst"), c("vera", "viewer"))) {
    add_user(folder, u[1], "a long password", role = u[2])
  }
  folder
}

test_that("only members, the owner and administrators see a project", {
  folder <- project_folder()
  id <- save_project(folder, person("sara", "analyst"), name = "India", members = "vera")
  place_scenario(folder, person("sara", "analyst"), "Secret", id)
  sees <- function(name, role) can_see(folder, person(name, role), c("secret", "Example"))
  expect_equal(sees("sara", "analyst"), c(TRUE, TRUE))
  expect_equal(sees("vera", "viewer"), c(TRUE, TRUE))
  expect_equal(sees("boss", "admin"), c(TRUE, TRUE))
  expect_equal(sees("omar", "analyst"), c(FALSE, TRUE))

  save_project(folder, person("sara", "analyst"), id, "India", members = "omar")
  expect_equal(sees("omar", "analyst"), c(TRUE, TRUE))
  expect_equal(sees("vera", "viewer"), c(FALSE, TRUE))
})

test_that("only the owner or an administrator changes a project", {
  folder <- project_folder()
  sara <- person("sara", "analyst")
  omar <- person("omar", "analyst")
  id <- save_project(folder, sara, name = "India", members = c("omar", "vera"))
  expect_error(save_project(folder, omar, id, "Mine now"), "Only the project's owner")
  expect_error(save_project(folder, person("vera", "viewer"), name = "Try"), "cannot create")
  expect_error(save_project(folder, omar, name = "india"), "already a project")
  expect_error(save_project(folder, sara, name = " "), "Give the project a name")
  expect_error(save_project(folder, sara, id, "India", members = "nobody"), "no user")
  expect_equal(save_project(folder, person("boss", "admin"), id, "India 2"), id)
})

test_that("scenarios cannot be taken from other people", {
  folder <- project_folder()
  sara <- person("sara", "analyst")
  omar <- person("omar", "analyst")
  hers <- save_project(folder, sara, name = "Hers", members = "omar")
  his <- save_project(folder, omar, name = "His")
  place_scenario(folder, sara, "A", hers)
  expect_error(assign_scenarios(folder, omar, his, "A"), "cannot move")
  expect_error(assign_scenarios(folder, omar, his, "An open example"), "cannot move")
  expect_error(place_scenario(folder, sara, "B", his), "not in this project")
  assign_scenarios(folder, person("boss", "admin"), his, c("A", "An open example"))
  expect_equal(can_see(folder, sara, c("A", "An open example")), c(FALSE, FALSE))
})

test_that("the projects screen saves members and refuses other people's projects", {
  folder <- project_folder()
  names <- shiny::reactive("Example")
  shiny::testServer(projects_server, args = list(folder = folder, user = person("sara", "analyst"), names = names), {
    session$setInputs(name = "India", description = "Text", create = 1)
    expect_equal(projects()$name, "India")
    session$setInputs(new_name = "India CEPA", new_description = "", members = "omar", save = 1)
    expect_equal(projects()$name, "India CEPA")
    expect_equal(project_members(folder, open()), "omar")
  })
  shiny::testServer(projects_server, args = list(folder = folder, user = person("omar", "analyst"), names = names), {
    session$setInputs(table_rows_selected = 1, new_name = "Taken", new_description = "", members = "vera", save = 1)
    expect_equal(projects()$name, "India CEPA")
  })
})

test_that("a moved scenario shows in its new project", {
  folder <- project_folder()
  boss <- person("boss", "admin")
  save_project(folder, boss, name = "India")
  shiny::testServer(projects_server, args = list(folder = folder, user = boss, names = shiny::reactive("Example")), {
    session$setInputs(table_rows_selected = 1)
    expect_match(output$details$html, "None yet")
    session$setInputs(move = "Example", move_now = 1)
    expect_match(output$details$html, "<li>Example</li>")
  })
})
