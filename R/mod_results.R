results_ui <- function(id, export = TRUE) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      selectInput(ns("run"), "Scenario", NULL),
      selectInput(ns("region"), "Region", NULL),
      selectInput(ns("year"), "Year", NULL),
      if (export) downloadButton(ns("download"), "Download results (CSV)")
    ),
    uiOutput(ns("note")),
    uiOutput(ns("cards")),
    uiOutput(ns("responses")),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(full_screen = TRUE, plotly::plotlyOutput(ns("path"), height = 360)),
      bslib::card(full_screen = TRUE, plotly::plotlyOutput(ns("sectors"), height = 360))
    ),
    bslib::card(bslib::card_header("Output and jobs by sector"), DT::DTOutput(ns("jobs"), fill = FALSE)),
    bslib::card(
      bslib::card_header("Exports by partner and product"),
      selectInput(ns("partner"), "Export market", NULL),
      DT::DTOutput(ns("trade"), fill = FALSE)
    ),
    bslib::card(bslib::card_header("Scenario settings"), tableOutput(ns("settings")))
  )
}

# `runs` is a reactive list of runs. It changes when a background run finishes.
results_server <- function(id, runs, export = TRUE) {
  moduleServer(id, function(input, output, session) {
    observeEvent(runs(), {
      old <- input$run
      updateSelectInput(session, "run", choices = names(runs()),
                        selected = if (isTRUE(old %in% names(runs()))) old else names(runs())[1])
    })
    run <- reactive({ req(input$run); req(runs()[[input$run]]) })

    observeEvent(run(), {
      keep <- function(old, options) if (isTRUE(old %in% options)) old else options[1]
      regions <- unique(c(agreement_regions(run()), run_regions(run())))
      updateSelectInput(session, "region", choices = choices(run(), regions), selected = keep(input$region, regions))
      years <- rev(run()$years)
      updateSelectInput(session, "year", choices = years, selected = keep(input$year, years))
    })
    observeEvent(list(run(), input$region), {
      req(input$region)
      # Trade between two regions outside the agreement is not saved
      trade <- run()$results
      partners <- unique(trade$partner[trade$measure == "trade" & trade$region == input$region])
      partners <- intersect(unique(c(agreement_regions(run()), run_regions(run()))), setdiff(partners, input$region))
      updateSelectInput(session, "partner", choices = choices(run(), partners))
    })
    picked <- reactive({
      req(input$region, input$region %in% run_regions(run()))
      r <- run()$results
      r[r$region == input$region, ]
    })
    this_year <- reactive({ req(input$year); d <- picked(); d[d$year == as.integer(input$year), ] })

    output$note <- renderUI(if (!length(runs())) p("There are no scenarios here yet.") else {
      div(class = "alert alert-warning", strong(paste0("Model: ", method_name(run()), ". ")),
          paste(c(grouping_sentence(run()), run()$note, run()$about, if (isTRUE(input$region %in% run_regions(run()))) assets_note(list(run()), input$region, max(run()$years))),
                collapse = " "))
    })
    output$cards <- renderUI({
      d <- this_year()
      # Runs from before version 0.7.0 have no investment figures
      boxes <- lapply(intersect(REGION_MEASURES, d$measure), function(v) {
        x <- d[d$measure == v, ]
        info <- measure_info(v)
        bslib::value_box(
          title = info$label, value = format_effect(v, x$percent, x$change),
          p(class = "small", sprintf("%s to %s %s", format_amount(x$baseline, info$unit),
                                     format_amount(x$policy, info$unit),
                                     if (info$unit == "Index") "(index)" else info$unit)))
      })
      do.call(bslib::layout_column_wrap, c(list(width = 1 / 3, fill = FALSE), boxes))
    })
    output$responses <- renderUI({
      req(input$region, input$year)
      d <- responses_table(run(), input$region, as.integer(input$year))
      if (!is.null(d)) bslib::card(
        bslib::card_header("How far the results depend on the model's settings"),
        p(class = "text-muted small mb-0", RESPONSES_NOTE), DT::DTOutput(session$ns("range")))
    })
    output$range <- DT::renderDT({
      d <- req(responses_table(run(), req(input$region), as.integer(req(input$year))))
      DT::datatable(d, rownames = FALSE, fillContainer = FALSE,
                    options = list(dom = "t", ordering = FALSE, columnDefs = list(list(className = "text-end", targets = 1:3))))
    })
    output$path <- plotly::renderPlotly({
      d <- picked()
      d <- d[d$measure %in% c("gdp", "consumption", "exports", "imports"), ]
      d$series <- factor(measure_info(d$measure)$label, unique(measure_info(d$measure)$label))
      line_chart(d, "Effect of the agreement by year")
    })
    output$sectors <- plotly::renderPlotly({
      d <- this_year()
      d <- d[d$measure == "output", ]
      d$name <- display(run(), d$item)
      bar_chart(d, paste("Output by sector,", input$year))
    })
    output$jobs <- DT::renderDT({
      req(input$region %in% run_regions(run()), input$year)
      table <- sector_table(run(), input$region, as.integer(input$year))
      DT::datatable(table, rownames = FALSE, fillContainer = FALSE,
                    options = list(dom = "t", ordering = FALSE, pageLength = 50,
                                   columnDefs = list(list(className = "text-end", targets = seq_len(ncol(table) - 1)))))
    })
    output$trade <- DT::renderDT({
      req(input$partner)
      d <- this_year()
      d <- d[d$measure == "trade" & d$partner == input$partner, ]
      table <- data.frame(Product = display(run(), d$item), Baseline = d$baseline,
                          Agreement = d$policy, Change = format_change(d$change), `Change (%)` = d$percent,
                          check.names = FALSE)
      out <- DT::datatable(table, rownames = FALSE, fillContainer = FALSE, options = list(dom = "t", pageLength = 50, ordering = FALSE,
                                          columnDefs = list(list(className = "text-end", targets = 1:4))),
                           caption = "USD million at base-year prices")
      DT::formatRound(DT::formatRound(out, 2:3, 0), 5, 2)
    })
    output$settings <- renderTable({
      s <- run()$schedules
      final <- s[!duplicated(s[c("measure", "exporter", "importer", "commodity")], fromLast = TRUE), ]
      first <- s[!duplicated(s[c("measure", "exporter", "importer", "commodity")]), ]
      data.frame(
        Change = change_label(final$measure, final$cut),
        From = display(run(), final$exporter), To = display(run(), final$importer),
        Products = ifelse(final$commodity == "all", "All", display(run(), final$commodity)),
        Years = ifelse(first$year == final$year, final$year, paste0(first$year, "-", final$year)))
    })
    if (export) output$download <- downloadHandler(
      filename = function() paste0("results-", gsub("[^a-z0-9]+", "-", tolower(run()$name)), ".csv"),
      content = function(file) write.csv(results_table(run()), file, row.names = FALSE, na = ""))
  })
}
