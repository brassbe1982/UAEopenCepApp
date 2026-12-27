# Names for a list of scenarios, grouped by dataset when there are several.
# `current` is the name of the dataset with the standard regions and sectors.
run_choices <- function(runs, current) {
  data <- run_dataset(runs)
  if (length(unique(data)) < 2) return(names(runs))
  groups <- c(intersect(current, data), setdiff(unique(data), current))
  labels <- ifelse(groups %in% current, "Current data", paste(ifelse(own_grouping(groups), "Own regions and sectors:", "Earlier data:"),
                                                             ifelse(own_grouping(groups), sub("^[^\"]*\"(.*)\".*$", "\\1", groups), groups)))
  setNames(lapply(groups, function(g) as.list(setNames(names(runs)[data == g], names(runs)[data == g]))), labels)
}

# What to select first: scenarios that can be used together
first_runs <- function(runs, current, n) {
  data <- run_dataset(runs)
  utils::head(names(runs)[data == c(intersect(current, data), data, "")[1]], n)
}

# Stops when a scenario cannot be run on this dataset, and says why
check_reusable <- function(run, dataset, years) {
  check_regions(run$schedules, run, dataset)
  check_schedules(run$schedules, dataset, years)
  check_years_left(run$schedules, years)
}

check_years_left <- function(schedules, years) {
  if (max(schedules$year) > max(years)) stop("This scenario goes on after ", max(years))
}

check_regions <- function(schedules, run, dataset) {
  gone <- setdiff(c(schedules$exporter, schedules$importer), dataset$sets$reg)
  if (length(gone)) {
    stop("This scenario uses ", paste(display(run, gone), collapse = " and "),
         ", which this version divides into other regions. Add its changes again with the new ones.")
  }
}

# A scenario's changes for the regions and sectors of `dataset`. They stay as they
# are when it has all of them, and are converted when only the groups differ.
fit_changes <- function(folder, schedules, run, dataset) {
  same <- identical(run$dataset, dataset$name) || identical(run$name, dataset$name) ||
    identical(mapping_of(run)[c("regions", "sectors")], mapping_of(dataset)[c("regions", "sectors")])
  if (same || !has_source(folder)) {
    check_regions(schedules, run, dataset)
    return(schedules)
  }
  from <- mapping_of(run)
  # Scenarios from much earlier versions can have regions that no mapping describes
  if (!all(c(schedules$exporter, schedules$importer) %in% from$regions)) check_regions(schedules, run, dataset)
  convert_schedules(schedules, from, mapping_of(dataset), load_source(file.path(folder, "model", "source")))
}

AVERAGED_NOTE <- paste("The changes were converted to other regions and sectors. Some cuts are now averages, weighted by the duty",
                       "or trade in GTAP. Look at the list before you run the scenario.")

# Start the same changes on the current dataset, in the same project
run_again <- function(folder, user, dataset, years, run) {
  if (!can(user, "run_scenarios")) stop("Your account cannot run scenarios")
  run$schedules <- fit_changes(folder, run$schedules, run, dataset)
  check_reusable(run, dataset, years)
  if (!model_name(run) %in% models_in(folder)) stop("This platform has no data for the model ", model_name(run))
  name <- paste(substr(run$name, 1, 69), "(new data)")
  project <- project_of(folder, run$name)
  link <- if (is.null(run$link)) fdi_link() else run$link
  start_job(folder, name, run$schedules, user, if (!is.na(project)) project, link, model_name(run), closure = closure_of(run),
            about = if (is.null(run$about)) "" else run$about, range = !is.null(run$range))
  record(folder, user$username, "scenario started", name)
  name
}

# Shows a note with a button when the chosen scenarios use different datasets.
# `picked` is a reactive list of runs. `again` starts one run and gives its new
# name, or is NULL for people who cannot run scenarios.
mixed_data_note <- function(input, output, session, picked, current, again = NULL) {
  output$mixed <- renderUI({
    req(length(picked()) > 0, mixed_data(picked()))
    older <- names(picked())[run_dataset(picked()) != current]
    div(class = "alert alert-warning",
        p(if (any(own_grouping(run_dataset(picked())))) "These scenarios have different regions and sectors, so their figures cannot be put side by side." else
          "These scenarios use different versions of the data, so their figures cannot be put side by side."),
        if (length(older)) p(if (all(own_grouping(run_dataset(picked()[older])))) "With other regions and sectors: " else "From an earlier version: ", strong(paste(older, collapse = ", "))),
        p(class = if (is.null(again)) "mb-0", if (is.null(again)) "Remove them from the list." else
          "Remove them from the list, or run them again with the current data and the standard regions and sectors. That takes about 3 to 6 minutes each."),
        if (!is.null(again) && length(older)) {
          actionButton(session$ns("again"), "Run them again with the current data", class = "btn-sm")
        })
  })
  observeEvent(input$again, {
    chosen <- picked()
    for (run in chosen[run_dataset(chosen) != current]) {
      tryCatch({
        name <- again(run)
        showNotification(paste0("Started: ", name, ". Its progress is in New scenario, under Runs."), duration = 15)
      }, error = function(e) {
        showNotification(paste0(run$name, ": ", conditionMessage(e)), type = "error", duration = 15)
      })
    }
  })
}
