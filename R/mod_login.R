login_ui <- function(id) {
  ns <- NS(id)
  div(
    class = "sign-in",
    bslib::card(
      bslib::card_body(
        tags$img(src = "cepa/brass-digital-lab.png", alt = "BRASS Digital Lab"),
        h1(class = "h4", app_title()),
        textInput(ns("username"), "Username", width = "100%"),
        passwordInput(ns("password"), "Password", width = "100%"),
        uiOutput(ns("message")),
        actionButton(ns("go"), "Sign in", class = "btn-primary"),
        # The Enter key in either box signs in
        tags$script(HTML(sprintf(
          "$('#%s, #%s').on('keydown', function(e) {
             if (e.key === 'Enter') { $(this).trigger('change'); $('#%s').click(); } });",
          ns("username"), ns("password"), ns("go"))))
      )
    ),
    div(class = "links", top_links())
  )
}

# Returns the signed-in user, or NULL
login_server <- function(id, folder) {
  moduleServer(id, function(input, output, session) {
    user <- reactiveVal()
    message <- reactiveVal()
    observeEvent(input$go, {
      message(NULL)
      req(is.null(user()))
      found <- tryCatch(sign_in(folder, input$username, input$password), error = function(e) {
        message(conditionMessage(e))
        NULL
      })
      if (is.null(found) && is.null(message())) message("The username or password is not correct.")
      user(found)
    })
    output$message <- renderUI(if (!is.null(message())) div(class = "alert alert-danger", message()))
    user
  })
}
