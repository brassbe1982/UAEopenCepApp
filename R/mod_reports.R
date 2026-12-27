REPORT_TYPES <- c("Word" = "docx", "PowerPoint" = "pptx", "PDF" = "pdf", "Excel, with every result" = "xlsx")

reports_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_columns(
    col_widths = c(6, 6),
    bslib::card(
      bslib::card_header("Make a report"),
      selectizeInput(ns("runs"), "Scenarios (up to 4)", NULL, multiple = TRUE, options = list(maxItems = 4), width = "100%"),
      bslib::layout_columns(selectInput(ns("region"), "Region", NULL), selectInput(ns("year"), "Year for the tables", NULL)),
      textInput(ns("title"), "Title", "Impact of the agreement", width = "100%"),
      textInput(ns("author"), "Prepared by (optional)", width = "100%"),
      textInput(ns("prepared_for"), "Prepared for (optional)", width = "100%"),
      textInput(ns("marking"), "Who may read it, shown on every page (optional)", width = "100%", placeholder = "For example: Internal"),
      textAreaInput(ns("introduction"), "Your introduction (optional)", width = "100%", rows = 4),
      radioButtons(ns("type"), "File", REPORT_TYPES, inline = TRUE),
      uiOutput(ns("mixed")),
      uiOutput(ns("make")),
      p(class = "text-muted small", "This can take up to a minute.")
    ),
    bslib::card(
      bslib::card_header("What the report contains"),
      tags$ul(lapply(c(
        "A cover, contents and an executive summary, in sentences made from the results",
        "The changes in each scenario",
        "The effect on GDP, consumption, trade, tariff revenue, prices and wages, also over time",
        "The effect on output and jobs in each sector, trade with the partners, foreign investment, and the partners' own GDP",
        "The method and its limits, and numbered tables and figures with their source",
        "Annexes: the saved runs behind every figure, what each sector contains, abbreviations and references"), tags$li)),
      p(class = "text-muted small", "Read the sentences and add your own judgement before you send it to anyone.")
    )
  )
}

# `current` and `again` are as in compare_server()
reports_server <- function(id, folder, user, runs, current = NULL, again = NULL) {
  moduleServer(id, function(input, output, session) {
    observeEvent(runs(), {
      old <- intersect(input$runs, names(runs()))
      updateSelectizeInput(session, "runs", choices = run_choices(runs(), current),
                           selected = if (length(old)) old else first_runs(runs(), current, 1))
    })
    picked <- reactive(runs()[intersect(input$runs, names(runs()))])
    mixed_data_note(input, output, session, picked, current, again)
    output$make <- renderUI({
      ready <- length(picked()) > 0 && !mixed_data(picked())
      if (ready) return(downloadButton(session$ns("download"), "Make the report", class = "btn-primary"))
      tags$button(type = "button", class = "btn btn-primary", disabled = NA, "Make the report")
    })
    observeEvent(picked(), {
      req(length(picked()) > 0, !mixed_data(picked()))
      first <- picked()[[1]]
      keep <- function(old, options) if (isTRUE(old %in% options)) old else options[1]
      regions <- unique(c(agreement_regions(first), run_regions(first)))
      years <- rev(Reduce(intersect, lapply(picked(), `[[`, "years")))
      # A report is usually about the country under study
      updateSelectInput(session, "region", choices = choices(first, regions),
                        selected = keep(input$region, c(intersect(names(country_of(first)), regions), regions)))
      updateSelectInput(session, "year", choices = years, selected = keep(input$year, years))
    })
    output$download <- downloadHandler(
      filename = function() {
        name <- gsub("(^-|-$)", "", gsub("[^a-z0-9]+", "-", tolower(input$title)))
        paste0(if (nzchar(name)) name else "report", ".", input$type)
      },
      content = function(file) {
        tryCatch({
          if (!can(user, "export")) stop("Your account cannot download reports")
          withProgress(message = "Making the report", value = 0.5, {
            write_report(picked(), file, input$region, as.integer(input$year), input$title, input$author, input$introduction,
                         input$marking, input$prepared_for)
          })
          record(folder, user$username, "report made", paste0(input$type, ": ", paste(names(picked()), collapse = "; ")))
        }, error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = 15)
          stop(e)
        })
      })
  })
}
