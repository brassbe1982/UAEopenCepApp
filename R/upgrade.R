#' Bring users and scenarios from the version before
#'
#' Looks next to this version's folder for the newest earlier one, named
#' `cepa-platform-` and its version number. Copies the users, the projects,
#' the scenarios that people ran and the regions and sectors that they chose. Nothing is copied when this version already
#' has users, and the earlier folder is never changed. With a PostgreSQL database,
#' the users are copied into it only when it has none.
#' @param folder The new version's platform folder
#' @return `TRUE` when users were copied, and `FALSE` otherwise
#' @export
#' @examples
#' root <- tempfile("versions-")
#' folders <- file.path(root, c("cepa-platform-0.21.0", "cepa-platform-1.0.0"), "platform")
#' for (f in folders) dir.create(f, recursive = TRUE)
#' add_user(folders[1], "sara", "a long pass phrase")
#' bring_from_earlier_version(folders[2])
#' unlink(root, recursive = TRUE)
bring_from_earlier_version <- function(folder) {
  # With a PostgreSQL database there is no accounts file, so a note says that this was done
  done <- file.path(folder, if (uses_postgres()) "brought-from.txt" else "accounts.sqlite")
  if (file.exists(done)) return(invisible(FALSE))
  here <- dirname(normalizePath(folder))
  number <- function(path) sub("^cepa-platform-", "", basename(path))
  others <- list.dirs(dirname(here), recursive = FALSE)
  others <- others[grepl("^cepa-platform-[0-9.]+$", basename(others)) & basename(others) != basename(here) &
                     file.exists(file.path(others, "platform", if (uses_postgres()) "runs" else "accounts.sqlite"))]
  if (grepl("^cepa-platform-[0-9.]+$", basename(here))) {
    others <- others[vapply(others, function(o) utils::compareVersion(number(o), number(here)) < 0, NA)]
  }
  if (!length(others)) return(invisible(FALSE))
  newest <- others[order(numeric_version(number(others)), decreasing = TRUE)][1]
  old <- file.path(newest, "platform")

  copied <- 0
  for (run in load_runs(file.path(old, "runs"))) {
    # Runs that came with the old version have no user, and are replaced by new ones
    if (is.null(run$user) || run$name %in% names(load_runs(file.path(folder, "runs")))) next
    save_run(run, file.path(folder, "runs"))
    copied <- copied + 1
  }
  # Regions and sectors that users chose, with their models
  own <- list.dirs(file.path(old, "groupings"), recursive = FALSE)
  if (length(own)) {
    dir.create(file.path(folder, "groupings"), showWarnings = FALSE)
    file.copy(own, file.path(folder, "groupings"), recursive = TRUE)
  }
  if (uses_postgres()) {
    copy_accounts_to_postgres(old)
    writeLines(basename(newest), done)
  } else if (!file.copy(file.path(old, "accounts.sqlite"), folder)) {
    stop("The users could not be copied from ", old)
  }
  message("Copied the users and ", copied, " of their scenarios from ", basename(newest))
  invisible(TRUE)
}
