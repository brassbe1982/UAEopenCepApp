# Model runs in the background, and calculations for a user's own regions and sectors. Each has a folder in jobs/ with its settings
# (job.rds), its progress (progress.txt) and, if it failed, error.txt. A run goes
# on when its user closes the browser or the app stops.

MAX_JOBS <- 2

# callr deletes a run's start-up script when its process object is cleaned from
# memory. On a busy computer that can happen before R has read the script, and
# the run then stops at once. Keeping the objects prevents it.
started_jobs <- new.env()

start_job <- function(folder, name, schedules, user, project = NULL, link = fdi_link(), model = MODELS[1],
                      grouping = "", closure = closure_choice(), about = "", range = FALSE) {
  start_parts(folder, name, list(list(name = name, schedules = schedules, about = about)), user, project, link, model, grouping, closure, range)
}

free_jobs <- function(folder) MAX_JOBS - sum(list_jobs(folder)$status == "Running")

# Starts one background process that runs one or more scenarios in turn. `name`
# is shown with the progress. Each part has a name, schedules and an about text.
start_parts <- function(folder, name, parts, user, project = NULL, link = fdi_link(), model = MODELS[1],
                        grouping = "", closure = closure_choice(), range = FALSE) {
  if (!model %in% models_in(folder, grouping)) stop("This platform has no data for the model ", model)
  names <- vapply(parts, `[[`, "", "name")
  running <- running_jobs(folder)
  taken <- c(unlist(lapply(running$id, function(id) job_names(folder, id))), names(load_runs(file.path(folder, "runs"))))
  # A spreadsheet reads a cell that starts with = or @ as a formula
  odd <- names[!grepl("^[[:alnum:]]", names)]
  if (length(odd)) stop("Start the scenario's name with a letter or a digit: ", odd[1])
  # Names that differ only in signs, such as "A-B" and "A B", would share a file
  used <- names[run_id(names) %in% run_id(taken)]
  if (length(used)) stop("There is already a scenario with this name: ", used[1])
  launch_job(folder, list(name = name, parts = parts, link = link, model = model, type = "scenario", grouping = grouping, closure = closure,
                          range = range),
             user, before = function() {
               # Before the run starts, so that its name and result are never open to others
               for (n in unique(c(name, names))) place_scenario(folder, user, n, project)
             })
}

running_jobs <- function(folder) {
  running <- list_jobs(folder)
  running <- running[running$status == "Running", ]
  if (nrow(running) >= MAX_JOBS) stop("Two runs are already running. Start this one when one has finished.")
  running
}

# Starts the background process for a job. `before` runs once it is sure to start.
launch_job <- function(folder, job, user, before = function() NULL) {
  running_jobs(folder)
  before()
  id <- paste0(format(Sys.time(), "%Y%m%d-%H%M%S-"), paste(sample(letters, 4), collapse = ""))
  path <- file.path(folder, "jobs", id)
  dir.create(path, recursive = TRUE)
  job <- c(list(id = id, user = user$username, created = Sys.time()), job)
  saveRDS(job, file.path(path, "job.rds"))
  process <- callr::r_bg(function(folder, id) getFromNamespace("work_on_job", "UAEopenCepApp")(folder, id),
                         list(folder = normalizePath(folder), id = id), supervise = FALSE, cleanup = FALSE,
                         stdout = file.path(path, "log.txt"), stderr = "2>&1")
  assign(id, process, envir = started_jobs)
  job$pid <- process$get_pid()
  job$started <- process$get_start_time()
  saveRDS(job, file.path(path, "job.rds"))
  id
}

# The scenarios that a job makes
job_names <- function(folder, id) {
  job <- readRDS(file.path(folder, "jobs", id, "job.rds"))
  c(job$name, vapply(job$parts, `[[`, "", "name"))
}

# Runs in the background process
work_on_job <- function(folder, id) {
  path <- file.path(folder, "jobs", id)
  job <- readRDS(file.path(path, "job.rds"))
  tryCatch({
    done <- 0
    progress <- function(...) {
      done <<- done + 1
      writeLines(as.character(min(1, done / length(years) / solutions)), file.path(path, "progress.txt"))
    }
    if (job_type(job) == "grouping") {
      years <- readRDS(model_file(folder, MODELS[1], "baseline.rds"))$years
      # The baseline is solved twice for each model
      solutions <- 2 * length(models_in(folder))
      build_grouping(folder, job$grouping, progress)
      file.create(file.path(path, "finished"))
      return(invisible())
    }
    grouping <- if (is.null(job$grouping)) "" else job$grouping
    dataset <- readRDS(model_file(folder, model_name(job), "dataset.rds", grouping))
    baseline <- readRDS(model_file(folder, model_name(job), "baseline.rds", grouping))
    years <- baseline$years
    closure <- closure_of(job)
    # Runs on a user's own regions and sectors have no range
    range <- isTRUE(job$range) && !is.null(baseline$variants)
    solutions <- sum(vapply(job$parts, function(p) solutions_needed(dataset, p$schedules, years, job$link, closure, range), 0))
    for (p in job$parts) {
      run <- run_model(dataset, baseline, p$schedules, p$name, about = p$about, progress = progress, link = job$link,
                       closure = closure, range = range)
      run$user <- job$user
      save_run(run, file.path(folder, "runs"))
    }
    file.create(file.path(path, "finished"))
  }, error = function(e) writeLines(conditionMessage(e), file.path(path, "error.txt")))
}

job_type <- function(job) if (is.null(job$type)) "scenario" else job$type

list_jobs <- function(folder) {
  files <- sort(Sys.glob(file.path(folder, "jobs", "*", "job.rds")), decreasing = TRUE)
  rows <- lapply(files, function(f) {
    job <- readRDS(f)
    path <- dirname(f)
    has <- function(name) file.exists(file.path(path, name))
    alive <- job_alive(job)
    progress <- if (has("progress.txt")) as.numeric(readLines(file.path(path, "progress.txt"), warn = FALSE)[1]) else 0
    status <- if (has("finished")) "Finished" else if (has("error.txt")) "Failed" else
      if (has("cancelled")) "Cancelled" else if (alive) "Running" else "Stopped"
    data.frame(id = job$id, name = job$name, user = job$user, created = job$created, status = status,
               type = job_type(job), grouping = if (is.null(job$grouping)) "" else job$grouping,
               progress = if (length(progress) && !is.na(progress)) progress else 0,
               error = if (has("error.txt")) paste(readLines(file.path(path, "error.txt")), collapse = " ") else "")
  })
  if (length(rows)) do.call(rbind, rows) else
    data.frame(id = character(), name = character(), user = character(), created = Sys.time()[0],
               status = character(), type = character(), grouping = character(), progress = numeric(), error = character())
}

job_process <- function(job) {
  if (is.null(job$pid)) return(NULL)
  tryCatch(ps::ps_handle(job$pid, job$started), error = function(e) NULL)
}

job_alive <- function(job) {
  # The process number is saved just after the start
  if (is.null(job$pid)) return(difftime(Sys.time(), job$created, units = "secs") < 30)
  process <- job_process(job)
  !is.null(process) && ps::ps_is_running(process) && !identical(ps::ps_status(process), "zombie")
}

cancel_job <- function(folder, id) {
  path <- file.path(folder, "jobs", id)
  job <- readRDS(file.path(path, "job.rds"))
  if (job_alive(job) && !is.null(job$pid)) ps::ps_kill(job_process(job))
  file.create(file.path(path, "cancelled"))
  invisible()
}
