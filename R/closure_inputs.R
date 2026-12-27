# ---- Choosing on a page ----------------------------------------------------------------

closure_inputs <- function(ns, country = "UAE") tags$details(
  class = "mb-3",
  tags$summary("What adjusts in the economy (model closure)"),
  div(class = "pt-2",
      lapply(names(closure_rules()), function(k) {
        rules <- closure_rules(country)[[k]]
        selectInput(ns(paste0("closure_", k)), CLOSURE_TITLES[[k]], setNames(names(rules), rules), width = "100%")
      }),
      p(class = "text-muted small", "The first choice in each list is the standard one. With any other, a run takes about half as long again,",
        "and its results are named after the choice. Run the same changes with both to see how much the results depend on it.")))

closure_input <- function(input) {
  # Its rules cannot be chosen
  if (identical(input$model, "GETAB-D")) return(closure_choice())
  one <- function(k) if (is.null(input[[paste0("closure_", k)]])) closure_choice()[[k]] else input[[paste0("closure_", k)]]
  closure_choice(one("investment"), one("labour"), one("taxes"))
}

# GDyn has only one rule for investment
closure_server <- function(input, session, model) {
  observeEvent(model(), {
    rules <- closure_rules()$investment
    if (model() == "GDyn") rules <- rules["returns"]
    updateSelectInput(session, "closure_investment", choices = setNames(names(rules), rules),
                      selected = if (isTRUE(input$closure_investment %in% names(rules))) input$closure_investment else "returns")
  })
}

show_closure <- function(session, closure) {
  for (k in names(closure)) updateSelectInput(session, paste0("closure_", k), selected = closure[[k]])
}
