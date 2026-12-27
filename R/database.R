# Where the users, the activity record and the projects are kept: in the file
# accounts.sqlite in the platform's folder, or in a PostgreSQL database when the
# environment variable CEPA_DATABASE is "postgresql". PostgreSQL's own variables
# (PGHOST, PGPORT, PGDATABASE, PGUSER, PGPASSWORD, PGSSLMODE) say which one.
# Scenarios are files in the platform's folder in both cases.

uses_postgres <- function() {
  kind <- tolower(Sys.getenv("CEPA_DATABASE", "sqlite"))
  if (!kind %in% c("sqlite", "postgresql")) stop('CEPA_DATABASE must be "sqlite" or "postgresql", not "', kind, '"')
  kind == "postgresql"
}

with_db <- function(folder, code) {
  db <- if (uses_postgres()) connect_postgres() else connect_sqlite(folder)
  on.exit(DBI::dbDisconnect(db))
  code(db)
}

connect_sqlite <- function(folder) {
  db <- DBI::dbConnect(RSQLite::SQLite(), file.path(folder, "accounts.sqlite"), synchronous = "normal")
  RSQLite::sqliteSetBusyHandler(db, 5000)
  for (sql in create_tables("INTEGER PRIMARY KEY", "COLLATE NOCASE")) DBI::dbExecute(db, sql)
  db
}

connect_postgres <- function() {
  if (!requireNamespace("RPostgres", quietly = TRUE)) stop("Install the package RPostgres to use a PostgreSQL database")
  db <- tryCatch(DBI::dbConnect(RPostgres::Postgres(), bigint = "numeric"), error = function(e) {
    stop("The PostgreSQL database cannot be reached: ", conditionMessage(e), call. = FALSE)
  })
  database <- paste(unlist(DBI::dbGetInfo(db)[c("host", "port", "dbname", "username")]), collapse = " ")
  if (!database %in% POSTGRES$ready) {
    tryCatch(DBI::dbWithTransaction(db, {
      DBI::dbExecute(db, "SET LOCAL client_min_messages TO warning")
      # One at a time, when two people open the platform for the first time together
      DBI::dbGetQuery(db, "SELECT pg_advisory_xact_lock(20140217)::text")
      for (sql in create_tables("INTEGER GENERATED ALWAYS AS IDENTITY PRIMARY KEY", "")) DBI::dbExecute(db, sql)
      DBI::dbExecute(db, "CREATE UNIQUE INDEX IF NOT EXISTS projects_name ON projects (lower(name))")
      DBI::dbExecute(db, "CREATE UNIQUE INDEX IF NOT EXISTS project_scenarios_name ON project_scenarios (lower(scenario))")
    }), error = function(e) {
      DBI::dbDisconnect(db)
      stop("The tables cannot be made in the PostgreSQL database: ", conditionMessage(e), call. = FALSE)
    })
    POSTGRES$ready <- c(POSTGRES$ready, database)
  }
  db
}

# The databases that this R session has already prepared
POSTGRES <- new.env(parent = emptyenv())

create_tables <- function(id, any_case) {
  c("CREATE TABLE IF NOT EXISTS users (
      username TEXT PRIMARY KEY, full_name TEXT NOT NULL, role TEXT NOT NULL,
      password_hash TEXT NOT NULL, active INTEGER NOT NULL DEFAULT 1, created_at TEXT NOT NULL)",
    "CREATE TABLE IF NOT EXISTS activity (
      at TEXT NOT NULL, username TEXT NOT NULL, action TEXT NOT NULL, detail TEXT NOT NULL)",
    sprintf("CREATE TABLE IF NOT EXISTS projects (
      id %s, name TEXT NOT NULL %s UNIQUE, description TEXT NOT NULL,
      owner TEXT NOT NULL, created_at TEXT NOT NULL)", id, any_case),
    "CREATE TABLE IF NOT EXISTS project_members (
      project_id INTEGER NOT NULL, username TEXT NOT NULL, PRIMARY KEY (project_id, username))",
    sprintf("CREATE TABLE IF NOT EXISTS project_scenarios (
      scenario TEXT PRIMARY KEY %s, project_id INTEGER NOT NULL)", any_case))
}

# Values are always passed apart from the SQL. PostgreSQL numbers their places.
db_get <- function(db, sql, values = NULL) DBI::dbGetQuery(db, number_places(db, sql), params = values)
db_run <- function(db, sql, values = NULL) DBI::dbExecute(db, number_places(db, sql), params = values)

number_places <- function(db, sql) {
  if (inherits(db, "SQLiteConnection")) return(sql)
  parts <- strsplit(paste0(sql, " "), "?", fixed = TRUE)[[1]]
  trimws(paste0(parts, c(sprintf("$%d", seq_len(length(parts) - 1)), ""), collapse = ""))
}

# Changes whenever someone changes a user or a project
accounts_state <- function(folder) {
  if (!uses_postgres()) return(paste(file.mtime(file.path(folder, "accounts.sqlite"))))
  with_db(folder, function(db) paste(db_get(db, "SELECT COUNT(*) AS n, MAX(at) AS at FROM activity"), collapse = " "))
}

# Copies the users, the activity record and the projects of a platform folder
# into an empty PostgreSQL database. The file stays as it is.
copy_accounts_to_postgres <- function(folder) {
  if (!uses_postgres() || !file.exists(file.path(folder, "accounts.sqlite")) || nrow(list_users(folder))) return(invisible(FALSE))
  tables <- c("users", "activity", "projects", "project_members", "project_scenarios")
  file <- connect_sqlite(folder)
  on.exit(DBI::dbDisconnect(file))
  old <- lapply(setNames(nm = tables), function(t) DBI::dbReadTable(file, t))
  if (!nrow(old$users)) return(invisible(FALSE))
  with_db(folder, function(db) DBI::dbWithTransaction(db, {
    for (t in tables) {
      place <- sprintf("INSERT INTO %s (%s) %s VALUES (%s)", t, paste(names(old[[t]]), collapse = ", "),
                       if (t == "projects") "OVERRIDING SYSTEM VALUE" else "", paste(rep("?", ncol(old[[t]])), collapse = ", "))
      if (nrow(old[[t]])) db_run(db, place, unname(as.list(old[[t]])))
    }
    # New projects continue after the highest number
    db_get(db, "SELECT setval(pg_get_serial_sequence('projects', 'id'), (SELECT COALESCE(MAX(id), 0) + 1 FROM projects), false)")
  }))
  message("Copied ", nrow(old$users), " users and ", nrow(old$projects), " projects into the PostgreSQL database")
  invisible(TRUE)
}
