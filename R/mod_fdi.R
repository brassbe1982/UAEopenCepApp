fdi_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      selectInput(ns("run"), "Scenario", NULL),
      selectInput(ns("region"), "Region", NULL),
      radioButtons(ns("side"), "Foreign direct investment (FDI)", c("In the region" = "host", "Held abroad" = "investor")),
      selectInput(ns("year"), "Year", NULL)
    ),
    uiOutput(ns("note")),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(full_screen = TRUE, plotly::plotlyOutput(ns("path"), height = 360)),
      bslib::card(full_screen = TRUE, plotly::plotlyOutput(ns("sectors"), height = 360))
    ),
    # GETAB-D has FDI inside the model: no assumptions next to it, and no sectors
    conditionalPanel("output.linked", ns = ns, bslib::card(
      bslib::card_header("How much the FDI assumptions matter"),
      p(class = "text-muted small mb-0", "Change from the baseline in the chosen year. The last column uses the highest estimates in the same studies."),
      DT::DTOutput(ns("range"), fill = FALSE))),
    bslib::card(bslib::card_header(textOutput(ns("by_partner"))), DT::DTOutput(ns("partners"), fill = FALSE)),
    conditionalPanel("output.linked", ns = ns, bslib::card(
      bslib::card_header("By sector"),
      selectInput(ns("partner"), "Partner", NULL),
      DT::DTOutput(ns("detail"), fill = FALSE)
    ))
  )
}

fdi_server <- function(id, runs) {
  moduleServer(id, function(input, output, session) {
    observeEvent(runs(), {
      old <- input$run
      updateSelectInput(session, "run", choices = names(runs()),
                        selected = if (isTRUE(old %in% names(runs()))) old else names(runs())[1])
    })
    picked <- reactive({ req(input$run); req(runs()[[input$run]]) })
    # Everything but the note stays empty for a run without these figures
    run <- reactive({ req(!is.null(picked()$fdi)); picked() })
    observeEvent(run(), {
      keep <- function(old, options) if (isTRUE(old %in% options)) old else options[1]
      regions <- agreement_regions(run())
      updateSelectInput(session, "region", choices = choices(run(), regions), selected = keep(input$region, regions))
      years <- rev(run()$years)
      updateSelectInput(session, "year", choices = years, selected = keep(input$year, years))
    })
    output$linked <- reactive(!has_own_fdi(run()))
    outputOptions(output, "linked", suspendWhenHidden = FALSE)
    region <- reactive({ req(input$region %in% agreement_regions(run())); input$region })
    title <- reactive({
      code <- region()
      paste(if (input$side == "host") "FDI in" else "FDI held abroad by", with_the(display(run(), code)))
    })
    totals <- function(...) fdi_totals(run(), region(), input$side, as.integer(req(input$year)), ...)

    observeEvent(list(run(), region()), {
      partners <- unique(c(setdiff(agreement_regions(run()), region()), setdiff(run_regions(run()), region())))
      updateSelectInput(session, "partner", choices = c("All partners" = "", choices(run(), partners)),
                        selected = if (isTRUE(input$partner %in% partners)) input$partner else "")
    })

    output$note <- renderUI(div(class = "alert alert-warning", if (is.null(picked()$fdi)) {
      paste(FDI_MISSING, "To add them, copy the scenario in New scenario and run it again.")
    } else {
      lapply(fdi_notes(list(run())), p, class = "mb-1")
    }))
    output$path <- plotly::renderPlotly({
      d <- run()$fdi
      d <- d[d[[input$side]] == region(), ]
      causes <- causes_in(d)
      sums <- rowsum(d[c("baseline", causes)], d$year)
      lines <- lapply(causes, function(cause) data.frame(
        year = as.integer(rownames(sums)), percent = 100 * sums[[cause]] / sums$baseline, series = FDI_CAUSES[[cause]]))
      d <- do.call(rbind, lines[colSums(abs(sums[causes])) >= 0.5])
      validate(need(!is.null(d), "This scenario barely changes FDI here."))
      d$series <- factor(d$series, unique(d$series))
      line_chart(d, paste0(title(), ": what changes it"))
    })
    output$sectors <- plotly::renderPlotly({
      validate(need(by_sector(run()), NO_SECTORS))
      d <- totals("sector")
      validate(need(nrow(d) > 0, "There is no FDI in the data here."))
      d$name <- display(run(), rownames(d))
      bar_chart(d, paste0("By sector, ", input$year))
    })
    show <- function(d, first, basis = NULL) {
      validate(need(nrow(d) > 0, "There is no FDI in the data here."))
      causes <- length(shown_causes(d))
      DT::datatable(fdi_table(d, display(run(), rownames(d)), first, basis), rownames = FALSE, fillContainer = FALSE,
                    caption = sprintf("USD million at %d prices", as.integer(run()$base_year)),
                    options = list(dom = "t", pageLength = 50, ordering = FALSE,
                                   columnDefs = list(list(className = "dt-left", targets = c(0, if (!is.null(basis)) 4 + causes)),
                                                     list(className = "text-end", targets = seq(1, 3 + causes)))))
    }
    output$by_partner <- renderText(paste0(title(), ", by partner, ", input$year))
    output$partners <- DT::renderDT({
      d <- totals("partner")
      show(d, "Partner", fdi_basis(run(), region(), input$side, rownames(d)))
    })
    output$range <- DT::renderDT({
      req(!has_own_fdi(run()))
      d <- range_table(run(), region(), as.integer(req(input$year)))
      validate(need(!is.null(d), "This scenario has no range: it adds no capital through FDI, or it was made before version 0.15.0."))
      DT::datatable(d, rownames = FALSE, fillContainer = FALSE,
                    options = list(dom = "t", ordering = FALSE, columnDefs = list(list(className = "text-end", targets = 1:3))))
    })
    output$detail <- DT::renderDT({
      req(by_sector(run()))
      show(totals("sector", if (isTRUE(nzchar(input$partner))) input$partner), "Sector")
    })
  })
}
