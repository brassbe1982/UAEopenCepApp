projects_ui <- function(id, user) {
  ns <- NS(id)
  bslib::layout_columns(
    col_widths = c(5, 7),
    div(
      bslib::card(bslib::card_header("Projects"), DT::DTOutput(ns("table"), fill = FALSE),
                  p(class = "text-muted small", "Click a project to open it.")),
      if (can(user, "run_scenarios")) bslib::card(
        bslib::card_header("Create a project"),
        textInput(ns("name"), "Name", width = "100%"),
        textAreaInput(ns("description"), "Description", width = "100%", rows = 2),
        div(actionButton(ns("create"), "Create the project", class = "btn-primary"))
      )
    ),
    uiOutput(ns("details"))
  )
}

# `names` is a reactive with the names of the scenarios the user can see
projects_server <- function(id, folder, user, names) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    projects <- reactiveVal(list_projects(folder, user))
    open <- reactiveVal(NULL)
    changed <- reactiveVal(0)  # scenarios can move while the projects stay the same
    attempt <- function(code, message) {
      tryCatch({
        force(code)
        projects(list_projects(folder, user))
        changed(changed() + 1)
        showNotification(message)
      }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
    }
    # Other people's changes to projects and scenarios
    observeEvent(names(), projects(list_projects(folder, user)))

    output$table <- DT::renderDT({
      changed()
      names()
      p <- projects()
      count <- table(factor(scenario_projects(folder)$project_id, p$id))
      DT::datatable(data.frame(Project = p$name, Owner = p$owner, Scenarios = as.vector(count)),
                    rownames = FALSE, selection = "single", fillContainer = FALSE,
                    options = list(dom = "t", ordering = FALSE, pageLength = 500,
                                   language = list(emptyTable = "No projects yet")))
    })
    observeEvent(input$table_rows_selected, open(projects()$id[input$table_rows_selected]))
    observeEvent(input$create, attempt({
      open(save_project(folder, user, name = input$name, description = input$description))
      updateTextInput(session, "name", value = "")
      updateTextAreaInput(session, "description", value = "")
    }, "Project created"))

    output$details <- renderUI({
      req(open())
      changed()
      p <- projects()
      p <- p[p$id == open(), ]
      req(nrow(p) == 1)
      inside <- names()[project_of(folder, names()) %in% p$id]
      list_of <- function(x) if (length(x)) tags$ul(lapply(x, tags$li)) else p(class = "text-muted", "None yet")
      scenarios <- bslib::card(bslib::card_header("Scenarios"), list_of(inside))
      if (!manages_project(folder, user, p$id)) {
        return(tagList(bslib::card(bslib::card_header(p$name), tags$p(p$description),
                                   tags$p(class = "text-muted small", paste("Owner:", p$owner))), scenarios))
      }
      users <- list_users(folder)
      users <- users[users$active == 1 & users$username != p$owner, ]
      others <- setdiff(movable_scenarios(folder, user, names()), inside)
      tagList(
        bslib::card(
          bslib::card_header(p$name),
          textInput(ns("new_name"), "Name", p$name, width = "100%"),
          textAreaInput(ns("new_description"), "Description", p$description, width = "100%", rows = 2),
          selectizeInput(ns("members"), "Members, who can see its scenarios",
                         setNames(users$username, users$full_name), project_members(folder, p$id),
                         multiple = TRUE, width = "100%"),
          tags$p(class = "text-muted small", paste0(
            "The owner (", p$owner, ") and administrators can always see the project.")),
          div(actionButton(ns("save"), "Save the project", class = "btn-primary"))
        ),
        scenarios,
        if (length(others)) bslib::card(
          bslib::card_header("Move scenarios into this project"),
          selectizeInput(ns("move"), NULL, others, multiple = TRUE, width = "100%"),
          tags$p(class = "text-muted small", "After the move, only this project's members can see them."),
          div(actionButton(ns("move_now"), "Move them"))
        )
      )
    })
    observeEvent(input$save, attempt(
      save_project(folder, user, open(), input$new_name, input$new_description, as.character(input$members)),
      "Project saved"))
    observeEvent(input$move_now, {
      req(input$move)
      attempt(assign_scenarios(folder, user, open(), input$move), "Scenarios moved")
    })
    projects
  })
}
