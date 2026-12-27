# The name at the top of every page. CEPA_TITLE can change it.
app_title <- function() Sys.getenv("CEPA_TITLE", opened$title)
opened <- new.env()
opened$title <- "UAE CEPA Impact Platform"

#' Open the platform
#'
#' The folder holds `model/` (dataset.rds and baseline.rds, and the same two files
#' for GDyn in `model/gdyn/` and for GETAB-D in `model/getab-d/`), `runs/` (saved
#' scenarios), `groupings/` (regions and sectors that users chose), `jobs/` (runs in progress) and `accounts.sqlite`. Keep it outside
#' the package and back it up. The users and projects can also be kept in a
#' PostgreSQL database, with the environment variables that the administrator guide lists. Add the first user with create_first_admin().
#' @param folder The platform's folder. create_example_platform() makes one with invented data.
#' @return A Shiny app. Print it, or give it to `shiny::runApp()`, to open the platform.
#' @export
#' @examples
#' if (interactive()) {
#'   folder <- create_example_platform(tempfile("platform-"))
#'   create_first_admin(folder)
#'   run_app(folder)
#' }
run_app <- function(folder = Sys.getenv("CEPA_FOLDER")) {
  folder <- normalizePath(folder, mustWork = TRUE)
  model <- function(file) {
    path <- model_file(folder, first_model(folder), file)
    if (!file.exists(path)) stop("Not found: ", path)
    readRDS(path)
  }
  dataset <- model("dataset.rds")
  years <- model("baseline.rds")$years
  models <- models_in(folder)
  opened$title <- if (names(country_of(dataset)) == "uae") "UAE CEPA Impact Platform" else "Trade Agreement Impact Platform"
  if (!nrow(list_users(folder))) stop("There are no users yet. Run create_first_admin() first.")
  options(shiny.sanitize.errors = TRUE)

  addResourcePath("cepa", system.file("www", package = "UAEopenCepApp", mustWork = TRUE))

  shinyApp(
    ui = bslib::page_fluid(
      title = app_title(),
      theme = bslib::bs_theme(version = 5, primary = "#8B6914"),
      design_files(),
      tags$script(HTML(sprintf(SIGN_OUT_WHEN_IDLE, idle_minutes()))),
      uiOutput("page")
    ),
    server = function(input, output, session) {
      user <- login_server("login", folder)
      output$page <- renderUI(if (is.null(user())) login_ui("login") else main_ui(user(), dataset, years, models, has_source(folder)))

      # The tab name arrives once the signed-in page is ready for its server code
      observeEvent(input$tab, once = TRUE, {
        u <- req(user())
        # The scenarios this user may see. Checked again when a run finishes or
        # when someone changes a project, which changes the accounts.
        accounts_changed <- reactivePoll(2000, session, function() accounts_state(folder), function() accounts_state(folder))
        everything <- reactivePoll(2000, session, function() {
          f <- list.files(file.path(folder, "runs"), "\\.rds$", full.names = TRUE)
          c(paste(f, file.mtime(f)), accounts_state(folder))
        }, function() {
          all <- load_runs(file.path(folder, "runs"))
          list(runs = all[can_see(folder, u, names(all))], projects = list_projects(folder, u),
               project = scenario_projects(folder))
        })
        # Only pass on real changes, so that a sign-in elsewhere does not redraw the page
        visible <- reactiveVal(list())
        chosen <- reactiveVal(list())
        projects <- reactiveVal(list_projects(folder, u))
        observe({
          now <- everything()
          projects(now$projects)
          same <- function(a, b) identical(run_keys(a), run_keys(b))
          if (!same(now$runs, isolate(visible()))) visible(now$runs)
          inside <- now$project$scenario[now$project$project_id %in% input$project]
          mine <- if (isTRUE(input$project != "all")) {
            now$runs[tolower(names(now$runs)) %in% tolower(inside)]
          } else {
            now$runs
          }
          if (!same(mine, isolate(chosen()))) chosen(mine)
        })
        # An open session ends when an administrator switches the user off or
        # changes the role, and when the password changes
        signed_in <- sign_in_state(folder, u$username)
        observeEvent(accounts_changed(), {
          if (!identical(sign_in_state(folder, u$username), signed_in)) end_session(session)
        })
        observeEvent(projects(), updateSelectInput(
          session, "project", choices = project_choices(projects()),
          selected = if (isTRUE(input$project %in% projects()$id)) input$project else "all"))

        groupings <- reactivePoll(3000, session, function() groupings_state(folder), function() list_groupings(folder))
        results_server("results", chosen, can(u, "export"))
        again <- if (can(u, "run_scenarios")) function(run) run_again(folder, u, dataset, years, run)
        compare_server("compare", chosen, dataset$name, again)
        levels_server("levels", folder, u, dataset, years, chosen, visible, projects, reactive(input$project), groupings)
        fdi_server("fdi", chosen)
        projects_server("projects", folder, u, reactive(names(visible())))
        if (can(u, "export")) reports_server("reports", folder, u, chosen, dataset$name, again)
        if (can(u, "run_scenarios")) {
          scenario_server("scenario", folder, u, dataset, years, visible, projects, reactive(input$project), groupings)
          if (has_source(folder)) groupings_server("groupings", folder, u)
        }
        if (can(u, "manage_users")) users_server("users", folder, u)
        account_server(input, session, folder, u)
      })
    }
  )
}

# The version in the address makes browsers fetch the files again after an update
design_files <- function() {
  version <- as.character(utils::packageVersion("UAEopenCepApp"))
  tags$head(tags$link(rel = "stylesheet", href = paste0("cepa/platform.css?", version)),
            tags$script(src = paste0("cepa/platform.js?", version)))
}

# CEPA_GITHUB can point the GitHub link to the project's own page
GTAP_PAGE <- "https://www.gtap.agecon.purdue.edu/"
top_links <- function() {
  link <- function(name, sign, address) {
    tags$a(icon(sign), span(class = "link-text", name), href = address, target = "_blank", rel = "noopener noreferrer", `aria-label` = name)
  }
  tagList(link("GitHub", "github", Sys.getenv("CEPA_GITHUB", "https://github.com")), link("GTAP", "book", GTAP_PAGE),
          tags$button(type = "button", class = "mode-switch", icon("moon"), icon("sun", style = "display: none;"), span(class = "link-text", "Dark")))
}

top_bar <- function() {
  div(class = "top-bar", tags$img(src = "cepa/brass-digital-lab.png", alt = "BRASS Digital Lab"), span(class = "top-title", app_title()), top_links())
}

# The browser goes back to the sign-in page. The server also closes its side, so
# that a browser that ignores the message gets nothing more.
end_session <- function(session) {
  session$reload()
  session$onFlushed(session$close)
}

# Signs out after some time without a key press or a click. Runs go on.
idle_minutes <- function() {
  minutes <- suppressWarnings(as.numeric(Sys.getenv("CEPA_IDLE_MINUTES", "30")))
  if (is.na(minutes) || minutes <= 0) stop("CEPA_IDLE_MINUTES must be a number above 0")
  minutes
}
SIGN_OUT_WHEN_IDLE <- "(function() {
  var last = Date.now();
  ['keydown', 'mousedown', 'touchstart', 'wheel'].forEach(function(e) {
    document.addEventListener(e, function() { last = Date.now(); }, {passive: true});
  });
  setInterval(function() {
    if (Date.now() - last > %f * 60000 && document.querySelector('.navbar')) location.reload();
  }, 5000);
})();"

run_keys <- function(runs) paste(names(runs), vapply(runs, function(r) format(r$created), ""))

project_choices <- function(p) c("All my scenarios" = "all", setNames(p$id, p$name))

# Own regions and sectors need GTAP's detailed data in the platform's folder: `detailed`
main_ui <- function(user, dataset, years, models = MODELS[1], detailed = TRUE) {
  panels <- list(
    bslib::nav_panel("Projects", projects_ui("projects", user)),
    bslib::nav_panel("Results", results_ui("results", can(user, "export"))),
    bslib::nav_panel("Comparison", compare_ui("compare")),
    bslib::nav_panel("Levels S1 to S4", levels_ui("levels", user, years, models, country_of(dataset))),
    bslib::nav_panel("Investment", fdi_ui("fdi")),
    if (can(user, "run_scenarios")) bslib::nav_panel("New scenario", scenario_ui("scenario", dataset, years, models)),
    if (can(user, "run_scenarios") && detailed) bslib::nav_panel("Regions and sectors", groupings_ui("groupings", user)),
    if (can(user, "export")) bslib::nav_panel("Reports", reports_ui("reports")),
    bslib::nav_spacer(),
    do.call(bslib::nav_menu, c(list(title = user$full_name, align = "right"), Filter(Negate(is.null), list(
      if (can(user, "manage_users")) bslib::nav_panel("Users", users_ui("users")),
      bslib::nav_item(actionLink("change_password", "Change my password")),
      bslib::nav_item(actionLink("about", "About")),
      bslib::nav_item(actionLink("sign_out", "Sign out"))))))
  )
  tagList(top_bar(), do.call(bslib::navset_bar, c(
    list(title = app_title(), id = "tab", selected = "Results", fluid = TRUE,
         header = div(class = "d-flex align-items-baseline gap-2 pt-3",
                      tags$label("Show scenarios from", `for` = "project"),
                      selectInput("project", NULL, project_choices(data.frame(id = integer(), name = character()))))),
    Filter(Negate(is.null), panels))))
}

about_box <- function() {
  version <- function(package) paste(package, utils::packageVersion(package))
  doi_link <- function(doi) tags$a(paste0("doi:", doi), href = paste0("https://doi.org/", doi), target = "_blank", rel = "noopener noreferrer")
  p <- related_publications()
  modalDialog(
    title = "About", size = "l", easyClose = TRUE, footer = modalButton("Close"),
    p(paste0(version("UAEopenCepa"), " and ", version("UAEopenCepApp"), ". Written by Ibrahim Niankara, funded by BRASS Digital Lab. Licence: GPL-3.")),
    h3("Related publications by the author", class = "h6"),
    tags$ul(lapply(seq_len(nrow(p)), function(i) {
      tags$li(paste0(p$authors[i], ". ", p$title[i], ". "), tags$em(p$published_in[i], .noWS = "after"), paste0(", ", p$details[i], ". "), doi_link(p$doi[i]))
    }))
  )
}

account_server <- function(input, session, folder, user) {
  observeEvent(input$about, showModal(about_box()))
  observeEvent(input$sign_out, session$reload())
  observeEvent(input$change_password, showModal(modalDialog(
    title = "Change my password",
    passwordInput("old_password", "Current password"),
    passwordInput("own_password", sprintf("New password (at least %d characters)", MIN_PASSWORD)),
    passwordInput("own_password_again", "New password again"),
    footer = tagList(modalButton("Cancel"), actionButton("save_password", "Save", class = "btn-primary"))
  )))
  observeEvent(input$save_password, tryCatch({
    if (input$own_password != input$own_password_again) stop("The two new passwords are different")
    if (is.null(sign_in(folder, user$username, input$old_password))) stop("The current password is not correct")
    set_password(folder, user$username, input$own_password)
    removeModal()
    showNotification("Password changed. Sign in again with the new one.")
  }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10)))
}
