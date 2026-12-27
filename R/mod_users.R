users_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_columns(
    col_widths = c(4, 8),
    div(
      bslib::card(
        bslib::card_header("Add a user"),
        textInput(ns("username"), "Username", width = "100%"),
        textInput(ns("full_name"), "Full name", width = "100%"),
        selectInput(ns("role"), "Role", ROLES, "analyst", width = "100%"),
        passwordInput(ns("password"), sprintf("First password (at least %d characters)", MIN_PASSWORD), width = "100%"),
        actionButton(ns("add"), "Add the user", class = "btn-primary")
      ),
      bslib::card(
        bslib::card_header("Change a user"),
        selectInput(ns("who"), "User", NULL, width = "100%"),
        selectInput(ns("new_role"), "Role", ROLES, width = "100%"),
        checkboxInput(ns("active"), "Can sign in", TRUE),
        actionButton(ns("change"), "Save the change"),
        passwordInput(ns("new_password"), "New password", width = "100%"),
        actionButton(ns("reset"), "Set the new password")
      )
    ),
    div(
      bslib::card(bslib::card_header("Users"), DT::DTOutput(ns("table"), fill = FALSE),
                  p(class = "text-muted small", paste(
                    "Analysts run scenarios. Viewers see and download results. Guests only see results.",
                    "A user with a new role, or who can no longer sign in, is signed out at once."))),
      bslib::card(bslib::card_header("Activity"), DT::DTOutput(ns("activity"), fill = FALSE),
                  p(class = "text-muted small", "The last 500 sign-ins, runs, reports and changes. Times are in UTC."))
    )
  )
}

users_server <- function(id, folder, user) {
  moduleServer(id, function(input, output, session) {
    users <- reactiveVal(list_users(folder))
    # Runs a change, then says what happened
    change <- function(code, message) {
      if (!can(user, "manage_users")) return()
      tryCatch({
        force(code)
        users(list_users(folder))
        showNotification(message)
      }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
    }
    observeEvent(users(), {
      names <- users()$username
      updateSelectInput(session, "who", choices = names, selected = if (isTRUE(input$who %in% names)) input$who else names[1])
    })
    observeEvent(input$who, {
      req(input$who)
      u <- users()[users()$username == input$who, ]
      updateSelectInput(session, "new_role", selected = u$role)
      updateCheckboxInput(session, "active", value = u$active == 1)
    })
    observeEvent(input$add, change({
      name <- trimws(input$full_name)
      add_user(folder, input$username, input$password, if (nzchar(name)) name else input$username,
               input$role, user$username)
      updateTextInput(session, "username", value = "")
      updateTextInput(session, "full_name", value = "")
      updateTextInput(session, "password", value = "")
    }, "User added"))
    observeEvent(input$change, change(update_user(folder, input$who, input$new_role, input$active, user$username),
                                      "Change saved"))
    observeEvent(input$reset, change({
      set_password(folder, input$who, input$new_password, user$username)
      updateTextInput(session, "new_password", value = "")
    }, "Password changed"))
    output$activity <- DT::renderDT({
      invalidateLater(30000)
      users()
      a <- list_activity(folder)
      DT::datatable(setNames(a, c("Time", "User", "Action", "Detail")), rownames = FALSE, selection = "none", fillContainer = FALSE,
                    options = list(dom = "ftp", order = list(), pageLength = 10))
    })
    output$table <- DT::renderDT({
      u <- users()
      DT::datatable(data.frame(Username = u$username, Name = u$full_name, Role = names(ROLES)[match(u$role, ROLES)],
                               `Can sign in` = ifelse(u$active == 1, "Yes", "No"), check.names = FALSE),
                    rownames = FALSE, selection = "none", fillContainer = FALSE, options = list(dom = "t", pageLength = 500))
    })
  })
}
