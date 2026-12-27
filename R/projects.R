# Projects group the scenarios of one piece of work and control who sees them.
# They are kept with the users. A scenario that is in no
# project, such as an example, is open to everyone who can sign in.

# The projects a user can open: all of them for an administrator, otherwise the
# user's own and those the user is a member of
list_projects <- function(folder, user) {
  with_db(folder, function(db) {
    db_get(db, "SELECT id, name, description, owner, created_at FROM projects
      WHERE ? = 1 OR owner = ? OR id IN (SELECT project_id FROM project_members WHERE username = ?)
      ORDER BY lower(name)", list(as.integer(user$role == "admin"), user$username, user$username))
  })
}

project_members <- function(folder, id) {
  with_db(folder, function(db) {
    db_get(db, "SELECT username FROM project_members WHERE project_id = ? ORDER BY username", list(id))$username
  })
}

# One row per scenario that is in a project
scenario_projects <- function(folder) {
  with_db(folder, function(db) db_get(db, "SELECT scenario, project_id FROM project_scenarios"))
}

manages_project <- function(folder, user, id) {
  p <- list_projects(folder, user)
  isTRUE(user$role == "admin" && id %in% p$id) ||
    (can(user, "run_scenarios") && isTRUE(p$owner[p$id == id] == user$username))
}

save_project <- function(folder, user, id = NULL, name, description = "", members = character()) {
  name <- trimws(name)
  if (!nzchar(name) || nchar(name) > 80) stop("Give the project a name of up to 80 characters")
  if (is.null(id) && !can(user, "run_scenarios")) stop("Your account cannot create projects")
  if (!is.null(id) && !manages_project(folder, user, id)) stop("Only the project's owner can change it")
  unknown <- setdiff(members, list_users(folder)$username)
  if (length(unknown)) stop("There is no user called ", unknown[1])
  id <- with_db(folder, function(db) DBI::dbWithTransaction(db, {
    same <- db_get(db, "SELECT id FROM projects WHERE lower(name) = lower(?)", list(name))$id
    if (length(setdiff(same, id))) stop("There is already a project with this name")
    if (is.null(id)) {
      id <- db_get(db, "INSERT INTO projects (name, description, owner, created_at) VALUES (?, ?, ?, ?) RETURNING id",
                   list(name, description, user$username, timestamp()))$id
    } else {
      db_run(db, "UPDATE projects SET name = ?, description = ? WHERE id = ?", list(name, description, id))
      db_run(db, "DELETE FROM project_members WHERE project_id = ?", list(id))
    }
    for (m in unique(members)) db_run(db, "INSERT INTO project_members VALUES (?, ?)", list(id, m))
    id
  }))
  record(folder, user$username, "project saved", name)
  id
}

# Put scenarios in a project. Moving one out of another project needs both.
assign_scenarios <- function(folder, user, id, scenarios) {
  if (!manages_project(folder, user, id)) stop("Only the project's owner can add scenarios to it")
  allowed <- movable_scenarios(folder, user, scenarios)
  if (length(setdiff(scenarios, allowed))) stop("You cannot move the scenario ", setdiff(scenarios, allowed)[1])
  with_db(folder, function(db) for (s in scenarios) put_in_project(db, s, id))
  for (s in scenarios) record(folder, user$username, "scenario put in project", s)
}

# Open scenarios belong to everyone, so only an administrator can take them away
movable_scenarios <- function(folder, user, scenarios) {
  project <- project_of(folder, scenarios)
  ok <- vapply(project, function(p) {
    if (is.na(p)) user$role == "admin" else manages_project(folder, user, p)
  }, NA)
  scenarios[ok]
}

# Where a new scenario goes. No project means that everyone can see it.
place_scenario <- function(folder, user, name, project = NULL) {
  if (!is.null(project) && !project %in% list_projects(folder, user)$id) stop("You are not in this project")
  with_db(folder, function(db) put_in_project(db, name, project))
}

put_in_project <- function(db, scenario, project) {
  DBI::dbWithTransaction(db, {
    db_run(db, "DELETE FROM project_scenarios WHERE lower(scenario) = lower(?)", list(scenario))
    if (!is.null(project)) db_run(db, "INSERT INTO project_scenarios VALUES (?, ?)", list(scenario, project))
  })
}

project_of <- function(folder, scenarios) {
  s <- scenario_projects(folder)
  s$project_id[match(tolower(scenarios), tolower(s$scenario))]
}

# Which of these scenarios the user may see
can_see <- function(folder, user, scenarios) {
  project <- project_of(folder, scenarios)
  is.na(project) | project %in% list_projects(folder, user)$id
}
