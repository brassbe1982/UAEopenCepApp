compare_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      selectizeInput(ns("runs"), "Scenarios (up to 4)", NULL, multiple = TRUE, options = list(maxItems = 4)),
      selectInput(ns("region"), "Region", NULL),
      selectInput(ns("measure"), "Measure", with(measure_info(setdiff(REGION_MEASURES, "trade_balance")), setNames(id, label))),
      selectInput(ns("year"), "Year", NULL)
    ),
    uiOutput(ns("mixed")),
    uiOutput(ns("note")),
    bslib::card(full_screen = TRUE, plotly::plotlyOutput(ns("path"), height = 380)),
    bslib::card(bslib::card_header("Change from the baseline"), DT::DTOutput(ns("table"), fill = FALSE))
  )
}

# `current` is the name of the dataset that new runs use. `again` starts an older
# scenario on it, see mixed_data_note().
compare_server <- function(id, runs, current = NULL, again = NULL) {
  moduleServer(id, function(input, output, session) {
    observeEvent(runs(), {
      old <- intersect(input$runs, names(runs()))
      updateSelectizeInput(session, "runs", choices = run_choices(runs(), current),
                           selected = if (length(old)) old else first_runs(runs(), current, 3))
    })
    # Another project can have been chosen since these were picked
    chosen <- reactive(runs()[intersect(input$runs, names(runs()))])
    mixed_data_note(input, output, session, chosen, current, again)
    picked <- reactive({
      chosen <- chosen()
      validate(need(length(chosen) > 0, "Choose at least one scenario."))
      # Figures from different datasets have different regions and base years
      # The note above the chart says why nothing is shown
      req(!mixed_data(chosen))
      chosen
    })
    observeEvent(picked(), {
      first <- picked()[[1]]
      regions <- unique(c(agreement_regions(first), run_regions(first)))
      years <- rev(Reduce(intersect, lapply(picked(), `[[`, "years")))
      region <- if (isTRUE(input$region %in% regions)) input$region else regions[1]
      year <- if (isTRUE(input$year %in% years)) input$year else years[1]
      updateSelectInput(session, "region", choices = choices(first, regions), selected = region)
      updateSelectInput(session, "year", choices = years, selected = year)
    })
    # A measure that only one of the models has shows n/a for the other
    rows <- reactive({
      req(input$region)
      do.call(rbind, lapply(names(picked()), function(n) {
        r <- picked()[[n]]$results
        cbind(series = n, r[r$region == input$region & r$measure %in% REGION_MEASURES, ])
      }))
    })
    output$note <- renderUI({
      says <- c(models_note(picked()), grouping_sentence(picked()[[1]]), picked()[[1]]$note, if (isTRUE(input$region %in% run_regions(picked()[[1]]))) assets_note(picked(), input$region, max(picked()[[1]]$years)))
      if (any(nzchar(says))) div(class = "alert alert-warning", paste(says, collapse = " "))
    })
    output$path <- plotly::renderPlotly({
      d <- rows()
      d <- d[d$measure == input$measure, ]
      validate(need(nrow(d) > 0, "These scenarios have no figures for this measure."))
      d$series <- factor(d$series, names(picked()), series_names(picked()))
      line_chart(d, paste0(measure_info(input$measure)$label, ", ", display(picked()[[1]], input$region)))
    })
    output$table <- DT::renderDT({
      req(input$year)
      d <- rows()
      d <- d[d$year == as.integer(input$year), ]
      table <- data.frame(Measure = measure_info(REGION_MEASURES)$label)
      for (n in names(picked())) {
        x <- d[d$series == n, ]
        at <- match(REGION_MEASURES, x$measure)
        table[[n]] <- format_effect(REGION_MEASURES, x$percent[at], x$change[at])
      }
      names(table)[-1] <- series_names(picked())
      table <- table[rowSums(table[-1] != "n/a") > 0, , drop = FALSE]
      DT::datatable(table, rownames = FALSE, fillContainer = FALSE,
                    options = list(dom = "t", ordering = FALSE,
                                   columnDefs = list(list(className = "text-end", targets = seq_along(picked())))))
    })
  })
}
