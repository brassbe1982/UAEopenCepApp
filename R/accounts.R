# User accounts. Passwords are stored as salted scrypt hashes, so nobody can read
# them. R/database.R says where they are kept.

ROLES <- c(Administrator = "admin", Analyst = "analyst", Viewer = "viewer", Guest = "guest")
PERMISSIONS <- list(
  run_scenarios = c("admin", "analyst"),
  export = c("admin", "analyst", "viewer"),
  manage_users = "admin"
)
MIN_PASSWORD <- 12
MAX_FAILURES <- 5
LOCK_MINUTES <- 15

can <- function(user, permission) isTRUE(user$role %in% PERMISSIONS[[permission]])

timestamp <- function(time = Sys.time()) format(time, "%Y-%m-%d %H:%M:%S", tz = "UTC")

record <- function(folder, username, action, detail = "") {
  with_db(folder, function(db) {
    db_run(db, "INSERT INTO activity VALUES (?, ?, ?, ?)",
                   list(timestamp(), username, action, detail))
  })
  invisible()
}

list_users <- function(folder) {
  with_db(folder, function(db) {
    db_get(db, "SELECT username, full_name, role, active, created_at FROM users ORDER BY username")
  })
}

clean_username <- function(username) tolower(trimws(username))

check_password <- function(password) {
  if (nchar(password) < MIN_PASSWORD) stop("The password needs at least ", MIN_PASSWORD, " characters")
}

#' Add a user, or give a user a new password
#' @param folder The platform's folder
#' @param username 3 to 30 letters, digits, dots, dashes or underscores
#' @param password At least 12 characters
#' @param full_name Name shown in the app
#' @param role "admin", "analyst" (can run scenarios), "viewer" (can download
#'   results) or "guest" (can only look)
#' @param by The user who makes the change
#' @return Nothing, invisibly. Stops with a message when the name or password cannot be used.
#' @export
#' @examples
#' folder <- tempfile("platform-")
#' dir.create(folder)
#' add_user(folder, "sara", "a long pass phrase", "Sara", role = "analyst")
#' set_password(folder, "sara", "another pass phrase")
#' unlink(folder, recursive = TRUE)
add_user <- function(folder, username, password, full_name = username, role = "analyst", by = "system") {
  username <- clean_username(username)
  if (!grepl("^[a-z0-9._-]{3,30}$", username)) {
    stop("The username needs 3 to 30 letters, digits, dots, dashes or underscores")
  }
  if (!role %in% ROLES) stop("Unknown role: ", role)
  check_password(password)
  hash <- sodium::password_store(password)
  with_db(folder, function(db) {
    if (nrow(db_get(db, "SELECT 1 FROM users WHERE username = ?", list(username)))) {
      stop("This username already exists")
    }
    db_run(db, "INSERT INTO users VALUES (?, ?, ?, ?, 1, ?)",
                   list(username, full_name, role, hash, timestamp()))
  })
  record(folder, by, "user added", paste0(username, " (", role, ")"))
}

#' @rdname add_user
#' @export
set_password <- function(folder, username, password, by = username) {
  check_password(password)
  username <- clean_username(username)
  changed <- with_db(folder, function(db) {
    db_run(db, "UPDATE users SET password_hash = ? WHERE username = ?",
                   list(sodium::password_store(password), username))
  })
  if (!changed) stop("There is no user called ", username)
  record(folder, by, "password changed", username)
}

update_user <- function(folder, username, role, active, by) {
  if (!role %in% ROLES) stop("Unknown role: ", role)
  with_db(folder, function(db) DBI::dbWithTransaction(db, {
    # Two administrators cannot switch each other off at the same moment
    if (uses_postgres()) db_run(db, "LOCK TABLE users IN SHARE ROW EXCLUSIVE MODE")
    db_run(db, "UPDATE users SET role = ?, active = ? WHERE username = ?",
                   list(role, as.integer(active), username))
    admins <- db_get(db, "SELECT COUNT(*) AS n FROM users WHERE role = 'admin' AND active = 1")$n
    if (!admins) stop("There must be at least one active administrator")
  }))
  record(folder, by, "user changed", paste0(username, " (", role, if (!active) ", not active", ")"))
}

# The user's details, or NULL with a wrong name or password. An account is locked
# for a while after several failures in a row.
sign_in <- function(folder, username, password) {
  # No real name or password is this long, and long ones would cost time and space
  if (!isTRUE(nchar(username) <= 100) || !isTRUE(nchar(password) <= 1000)) return(NULL)
  username <- clean_username(username)
  found <- with_db(folder, function(db) {
    since <- db_get(db, "SELECT MAX(at) AS at FROM activity WHERE username = ? AND
      action IN ('signed in', 'password changed')", list(username))$at
    start <- max(timestamp(Sys.time() - 60 * LOCK_MINUTES), since, na.rm = TRUE)
    failures <- db_get(db, "SELECT COUNT(*) AS n FROM activity WHERE username = ? AND
      action = 'sign-in failed' AND at >= ?", list(username, start))$n
    list(user = db_get(db, "SELECT * FROM users WHERE username = ? AND active = 1", list(username)),
         locked = failures >= MAX_FAILURES)
  })
  if (found$locked) {
    stop("Too many failed attempts. Try again in ", LOCK_MINUTES, " minutes.")
  }
  # An unknown name takes as long as a wrong password, so names cannot be guessed
  hash <- if (nrow(found$user)) found$user$password_hash else UNKNOWN_USER_HASH()
  if (!sodium::password_verify(hash, password) || !nrow(found$user)) {
    record(folder, username, "sign-in failed")
    return(NULL)
  }
  record(folder, username, "signed in")
  as.list(found$user[c("username", "full_name", "role")])
}

# Changes when the user is switched off, or gets another role or password. An open
# session then ends. NULL when the user can no longer sign in.
sign_in_state <- function(folder, username) {
  found <- with_db(folder, function(db) {
    db_get(db, "SELECT role, password_hash FROM users WHERE username = ? AND active = 1", list(username))
  })
  if (nrow(found)) paste(found$role, found$password_hash)
}

# The newest entries of the activity record
list_activity <- function(folder, rows = 500) {
  with_db(folder, function(db) {
    db_get(db, "SELECT at, username, action, detail FROM activity ORDER BY at DESC LIMIT ?", list(as.integer(rows)))
  })
}

UNKNOWN_USER_HASH <- local({
  hash <- NULL
  function() {
    if (is.null(hash)) hash <<- sodium::password_store(paste(stats::runif(4), collapse = ""))
    hash
  }
})

#' Create the first administrator, if there are no users yet
#'
#' Asks for a password in RStudio, or takes it from the environment variable
#' `CEPA_ADMIN_PASSWORD`. The username is "admin". With an empty PostgreSQL
#' database, the users and projects in the folder's accounts.sqlite are copied to
#' it first.
#' @param folder The platform's folder
#' @return `TRUE` when an administrator was added, `FALSE` when there were users already
#' @export
#' @examples
#' folder <- tempfile("platform-")
#' dir.create(folder)
#' add_user(folder, "omar", "a long pass phrase", role = "admin")
#' # There is a user, so nothing is asked
#' create_first_admin(folder)
#' unlink(folder, recursive = TRUE)
create_first_admin <- function(folder) {
  copy_accounts_to_postgres(folder)
  if (nrow(list_users(folder))) return(invisible(FALSE))
  password <- Sys.getenv("CEPA_ADMIN_PASSWORD")
  if (!nzchar(password)) {
    if (!requireNamespace("rstudioapi", quietly = TRUE) || !rstudioapi::isAvailable()) {
      stop("Set CEPA_ADMIN_PASSWORD to the first administrator's password")
    }
    password <- rstudioapi::askForPassword(paste0(
      "Choose a password for the user 'admin' (at least ", MIN_PASSWORD, " characters)"))
    if (is.null(password)) stop("The platform needs an administrator before it can open")
  }
  add_user(folder, "admin", password, "Administrator", "admin")
  invisible(TRUE)
}
