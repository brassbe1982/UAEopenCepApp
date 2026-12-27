#' Make a platform folder with invented data
#'
#' Fills a folder with the invented economy of `UAEopenCepa::example_dataset()`, its
#' baseline and two scenarios, so that every screen can be tried without GTAP data. Only the
#' model GETAB-D is in it, because the equations of GTAP-RD and GDyn belong to GTAP. It
#' takes about ten seconds.
#' @param folder A new or empty folder
#' @return The folder, for create_first_admin() and run_app()
#' @export
#' @examples
#' \donttest{
#' folder <- create_example_platform(tempfile("platform-"))
#' list.files(folder, recursive = TRUE)
#' unlink(folder, recursive = TRUE)
#' }
create_example_platform <- function(folder) {
  if (length(list.files(folder, all.files = TRUE, no.. = TRUE))) stop("The folder is not empty: ", folder)
  quiet <- function(...) NULL
  years <- 2025:2032
  economy <- example_dataset(years = years)
  baseline <- add_range(run_baseline(economy, years, progress = quiet), economy, progress = quiet)
  model <- file.path(folder, "model", "getab-d")
  dir.create(model, recursive = TRUE)
  saveRDS(economy, file.path(model, "dataset.rds"))
  saveRDS(baseline, file.path(model, "baseline.rds"))
  runs <- file.path(folder, "runs")
  save_run(example_result(), runs)
  cuts <- tariff_schedule("alba", "boreal", start = 2026, phase_in = 3)
  save_run(run_model(economy, baseline, cuts, "Boreal alone removes its tariffs", progress = quiet, range = TRUE,
                     about = "Boreal removes its tariffs on goods from Alba in three equal steps from 2026."), runs)
  normalizePath(folder)
}
