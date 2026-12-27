has_source <- function(folder) all(file.exists(file.path(folder, "model", "source", c("source.rds", "flows-1.rds", "flows-2.rds"))))

# ---- Groupings in the platform's folder ----------------------------------------------

STANDARD_GROUPING <- "Standard regions and sectors"

grouping_path <- function(folder, id) {
  if (!grepl("^[a-z0-9-]+$", id)) stop("Unknown grouping: ", id)
  file.path(folder, "groupings", id)
}

# One row for the platform's own grouping, which has the id "", and one for each
# that users made and whose calculation has finished
list_groupings <- function(folder) {
  row <- function(id, name, dataset, regions, sectors, user, created) {
    data.frame(id = id, name = name, dataset = dataset, regions = regions, sectors = sectors, user = user, created = created)
  }
  first <- read_once(model_file(folder, first_model(folder), "dataset.rds"))
  own <- lapply(Sys.glob(file.path(folder, "groupings", "*", "about.rds")), function(f) {
    if (!file.exists(file.path(dirname(f), "baseline.rds"))) return(NULL)
    a <- read_once(f)
    row(a$id, a$name, a$dataset, length(unique(a$mapping$regions$region)), length(unique(a$mapping$sectors$sector)), a$user, a$created)
  })
  own <- do.call(rbind, own)
  rbind(row("", STANDARD_GROUPING, first$name, length(first$sets$reg), length(first$sets$comm), "", as.POSIXct(NA)),
        if (!is.null(own)) own[order(own$created), ])
}

# Choices for a page. An empty value would only show as a grey hint there.
grouping_choices <- function(g) setNames(ifelse(nzchar(g$id), g$id, "(standard)"), g$name)
chosen_grouping <- function(value, g) if (isTRUE(value %in% g$id)) value else ""
selected_grouping <- function(value, g) if (isTRUE(value %in% g$id[nzchar(g$id)])) value else "(standard)"

grouping_about <- function(folder, id) read_once(file.path(grouping_path(folder, id), "about.rds"))

# The dataset to choose regions and sectors from, with the years that can be run
grouping_dataset <- function(folder, id = "") read_once(model_file(folder, first_model(folder), "dataset.rds", id))

# The grouping that a saved run used, or NA when it is no longer there
grouping_of <- function(folder, run) {
  g <- list_groupings(folder)
  g$id[match(run$dataset, g$dataset)]
}

# Keeps files that many screens read
read_once <- function(path) {
  key <- paste(normalizePath(path), file.mtime(path), file.size(path))
  if (is.null(files_read[[path]]) || files_read[[path]]$key != key) {
    assign(path, list(key = key, value = readRDS(path)), envir = files_read)
  }
  files_read[[path]]$value
}
files_read <- new.env()

# Starts the calculation of a user's own regions and sectors in the background
start_grouping <- function(folder, user, name, mapping) {
  if (!can(user, "run_scenarios")) stop("Your account cannot add regions and sectors")
  if (!has_source(folder)) stop("GTAP's detailed data is not in this platform's folder")
  name <- trimws(name)
  if (!nzchar(name) || nchar(name) > 60) stop("Give your regions and sectors a name of up to 60 characters")
  if (!grepl("^[[:alnum:]]", name)) stop("Start the name with a letter or a digit")
  mapping <- check_grouping(mapping)
  id <- gsub("(^-|-$)", "", gsub("[^a-z0-9]+", "-", tolower(iconv(name, "UTF-8", "ASCII//TRANSLIT", sub = ""))))
  if (!nzchar(id)) id <- "own"
  path <- grouping_path(folder, id)
  if (file.exists(file.path(path, "about.rds")) || tolower(name) == tolower(STANDARD_GROUPING)) {
    if (!grouping_failed(folder, id)) stop("There are already regions and sectors with this name")
    unlink(path, recursive = TRUE)
  }
  n <- c(length(unique(mapping$regions$region)), length(unique(mapping$sectors$sector)))
  about <- list(id = id, name = name, mapping = mapping, user = user$username, created = Sys.time(),
                dataset = sprintf("GTAP 10, 2014, own grouping \"%s\", %d regions, %d sectors", name, n[1], n[2]))
  launch_job(folder, list(name = paste("Regions and sectors:", name), parts = list(), model = MODELS[1], type = "grouping", grouping = id),
             user, before = function() {
               dir.create(path, recursive = TRUE, showWarnings = FALSE)
               saveRDS(about, file.path(path, "about.rds"))
             })
}

# A calculation that stopped before the first model was ready
grouping_failed <- function(folder, id) {
  if (file.exists(file.path(grouping_path(folder, id), "baseline.rds"))) return(FALSE)
  jobs <- list_jobs(folder)
  !any(jobs$status == "Running" & jobs$grouping == id & jobs$type == "grouping")
}

# Works in the background process. GTAP-RD can be used as soon as it is ready.
build_grouping <- function(folder, id, progress = function(...) NULL) {
  about <- grouping_about(folder, id)
  path <- grouping_path(folder, id)
  source <- load_source(file.path(folder, "model", "source"))
  first <- readRDS(model_file(folder, MODELS[1], "dataset.rds"))
  years <- readRDS(model_file(folder, MODELS[1], "baseline.rds"))$years
  keep <- function(x, ...) {
    file <- file.path(path, ...)
    dir.create(dirname(file), showWarnings = FALSE)
    saveRDS(x, paste0(file, ".part"))
    file.rename(paste0(file, ".part"), file)
  }
  dataset <- dataset_from_source(source, about$mapping, first[c("statements", "exogenous")], about$dataset, first$note)
  dataset$limits <- c(dataset$limits, grouping_limits(dataset))
  baseline <- run_baseline(dataset, years, progress = progress)
  keep(dataset, "dataset.rds")
  keep(baseline, "baseline.rds")
  # A model without a solution leaves the others as they are
  if ("GDyn" %in% models_in(folder) && !is.null(source$gdyn)) {
    gdyn <- NULL
    prepare <- function(model, make) tryCatch({
      made <- make()
      made_baseline <- run_baseline(made, years, progress = progress)
      keep(made, tolower(model), "dataset.rds")
      keep(made_baseline, tolower(model), "baseline.rds")
    }, error = function(e) writeLines(conditionMessage(e), file.path(path, paste0(tolower(model), "-error.txt"))))
    prepare("GDyn", function() {
      statements <- readRDS(model_file(folder, "GDyn", "dataset.rds"))$statements
      gdyn <<- gdyn_from_source(source, about$mapping, dataset, baseline, statements)
      gdyn
    })
    # GETAB-D takes what each region owns abroad from GDyn's data
    if ("GETAB-D" %in% models_in(folder) && !is.null(gdyn)) prepare("GETAB-D", function() build_getabd_dataset(dataset, gdyn))
  }
  invisible(path)
}

# What to know about results with a user's own regions and sectors
grouping_limits <- function(dataset) c(
  "The regions and sectors were chosen by a user of the platform. Results change with them, so compare scenarios that use the same ones.",
  if (any(dataset$fdi_basis$basis == "shared")) paste(
    "Where a region or sector is smaller than in the platform's standard set, its foreign investment is an estimate: the figure",
    "of the larger group, divided by capital and by assets held abroad."))

may_delete_grouping <- function(user, about) user$role == "admin" || identical(about$user, user$username)

delete_grouping <- function(folder, user, id) {
  about <- grouping_about(folder, id)
  if (!can(user, "run_scenarios") || !may_delete_grouping(user, about)) stop("Only the person who made it or an administrator can delete it")
  jobs <- list_jobs(folder)
  if (any(jobs$status == "Running" & jobs$grouping == id)) stop("A run is using these regions and sectors. Wait until it has finished.")
  unlink(grouping_path(folder, id), recursive = TRUE)
  record(folder, user$username, "regions and sectors deleted", about$name)
}
