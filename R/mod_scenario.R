# `models` holds the models that this platform has data for
model_choices <- function(models) setNames(models, MODEL_NAMES[models])

scenario_ui <- function(id, dataset, years, models = MODELS[1]) {
  ns <- NS(id)
  codes <- function(x) choices(dataset, x)
  regions <- codes(dataset$sets$reg)
  bslib::layout_columns(
    col_widths = c(5, 7),
    bslib::card(
      bslib::card_header("Add a change"),
      selectInput(ns("grouping"), "Regions and sectors", setNames("(standard)", STANDARD_GROUPING), width = "100%"),
      radioButtons(ns("measure"), NULL, 
                   c("Cut a tariff" = "tariff", "Lower trade costs" = "trade_cost",
                     if (!is.null(dataset$fdi)) c("Raise investment" = "fdi")), inline = TRUE),
      uiOutput(ns("explain")),
      selectInput(ns("exporter"), textOutput(ns("from"), inline = TRUE), regions, width = "100%"),
      selectInput(ns("importer"), textOutput(ns("to"), inline = TRUE), regions, selected = regions[2], width = "100%"),
      checkboxInput(ns("both"), "Make the same change in the other direction", TRUE, width = "100%"),
      selectizeInput(ns("products"), textOutput(ns("goods"), inline = TRUE), codes(dataset$sets$comm),
                     multiple = TRUE, width = "100%"),
      numericInput(ns("cut"), "Size of the cut (%)", 100, 0, 100, width = "100%"),
      bslib::layout_columns(
        fill = FALSE,
        selectInput(ns("start"), "First year", years, selected = years[if (length(years) >= 12) 12 else min(2, length(years))]),
        numericInput(ns("phase_in"), "Years to phase in", 5, 1, 30, step = 1)
      ),
      actionButton(ns("add"), "Add to the scenario"),
      uiOutput(ns("groups"))
    ),
    div(
      bslib::card(
        bslib::card_header("New scenario"),
        bslib::layout_columns(
          col_widths = c(8, 4), fill = FALSE, class = "align-items-end",
          selectInput(ns("source"), "Start from an earlier scenario (optional)", NULL, width = "100%"),
          div(class = "mb-3", actionButton(ns("copy"), "Copy changes", class = "w-100"))
        ),
        if (names(country_of(dataset)) == "uae") bslib::layout_columns(
          col_widths = c(8, 4), fill = FALSE, class = "align-items-end",
          selectInput(ns("agreement"), "Add the published tariff cuts of an agreement (optional)",
                      c("Choose an agreement" = "", published_agreements()), width = "100%"),
          div(class = "mb-3", actionButton(ns("add_published"), "Add cuts", class = "w-100"))
        ),
        DT::DTOutput(ns("changes"), fill = FALSE),
        div(actionButton(ns("remove"), "Remove the selected changes", class = "btn-sm")),
        selectInput(ns("model"), "Model", model_choices(models), width = "100%"),
        uiOutput(ns("about_model")),
        conditionalPanel("input.model == 'GETAB-D'", ns = ns, uiOutput(ns("range_choice"))),
        if (!is.null(dataset$fdi)) conditionalPanel("input.model != 'GETAB-D'", ns = ns, tags$details(
          class = "mb-3",
          tags$summary("Foreign direct investment (FDI) settings"),
          bslib::layout_columns(
            fill = FALSE, class = "pt-2",
            numericInput(ns("fdi_tariff"), "Rise in FDI for each point of tariff cut (%)", fdi_link()$tariff, 0, 10, 0.1),
            numericInput(ns("fdi_speed"), "Share of the gap that FDI closes each year (%)", 100 * fdi_link()$speed, 1, 100, 1),
            numericInput(ns("fdi_capital"), "Extra investment for each extra dollar of FDI (cents)", 100 * fdi_link()$new_capital, 0, 100, 10)),
          p(class = "text-muted small", paste0("These are averages from studies of other countries, not estimates for ", in_text(country_of(dataset)), "."),
            "Published ranges are 0.4 to 0.7%, 37 to 48% and 80 to 90 cents. For no effect of tariffs on FDI, enter 0 in the first box.",
            "For no effect of FDI on the economy, enter 0 in the last."))),
        conditionalPanel("input.model != 'GETAB-D'", ns = ns, closure_inputs(ns, country_of(dataset))),
        textInput(ns("name"), "Name of the scenario", width = "100%"),
        selectInput(ns("project"), "Project", NULL, width = "100%"),
        actionButton(ns("run"), "Run the scenario", class = "btn-primary"),
        p(class = "text-muted small",
          "With 40 regions, a run takes about 3 to 6 minutes with GTAP-RD and longer with GDyn or GETAB-D, depending on the computer. You can leave this page or close the browser while it works.")
      ),
      bslib::card(bslib::card_header("Runs"), uiOutput(ns("jobs")))
    )
  )
}

# `runs` is a reactive list of the runs the user can see, `projects` a reactive
# table of the user's projects, and `current` a reactive id of the chosen one.
# `dataset` is the one with the platform's own regions and sectors, and
# `groupings` a reactive result of list_groupings().
scenario_server <- function(id, folder, user, dataset, years, runs = reactive(list()),
                            projects = reactive(list_projects(folder, user)), current = reactive(""),
                            groupings = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    standard <- dataset
    ns <- session$ns
    changes <- reactiveVal(list())
    # Where the published cuts among the changes come from, shown with the results
    sources <- reactiveVal(character())
    # Shows the reason when something cannot be done
    attempt <- function(code) {
      tryCatch({ force(code); TRUE }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 10)
        FALSE
      })
    }

    observeEvent(groupings(), {
      g <- groupings()
      updateSelectInput(session, "grouping", choices = grouping_choices(g),
                        selected = selected_grouping(input$grouping, g))
    })
    grouping <- reactive(chosen_grouping(input$grouping, groupings()))
    chosen <- reactiveVal(standard)
    observeEvent(grouping(), {
      before <- isolate(chosen())
      dataset <- if (nzchar(grouping())) grouping_dataset(folder, grouping()) else standard
      if (identical(before$name, dataset$name)) return()
      # The changes so far go along to the new regions and sectors
      if (length(changes())) attempt({
        kept <- tryCatch(fit_changes(folder, do.call(rbind, changes()), before, dataset), error = function(e) {
          changes(list())
          stop(e)
        })
        changes(split_schedules(kept))
        if (isTRUE(attr(kept, "averaged"))) showNotification(AVERAGED_NOTE, type = "warning", duration = 15)
      })
      chosen(dataset)
      codes <- function(x) choices(dataset, x)
      keep <- function(old, options, other) if (isTRUE(old %in% options)) old else other
      regions <- dataset$sets$reg
      updateSelectInput(session, "exporter", choices = codes(regions), selected = keep(input$exporter, regions, regions[1]))
      updateSelectInput(session, "importer", choices = codes(regions), selected = keep(input$importer, regions, regions[2]))
      updateSelectizeInput(session, "products", choices = codes(dataset$sets$comm), selected = intersect(input$products, dataset$sets$comm))
      models <- models_in(folder, grouping())
      updateSelectInput(session, "model", choices = model_choices(models), selected = keep(input$model, models, models[1]))
    }, ignoreInit = TRUE)
    output$groups <- renderUI({
      dataset <- chosen()
      groups <- c(dataset$groups, dataset$products)
      if (length(groups)) tags$details(
        tags$summary(if (length(dataset$products)) "What is in each group" else "Countries in each group"),
        lapply(names(groups), function(g) {
          p(class = "small mb-1", strong(paste0(display(dataset, g), ": ")), paste(groups[[g]], collapse = ", "))
        }))
    })

    observeEvent(runs(), updateSelectInput(session, "source", choices = c("Choose a scenario" = "", names(runs())),
                                           selected = if (isTRUE(input$source %in% names(runs()))) input$source else ""))
    observeEvent(list(projects(), current()), {
      p <- projects()
      updateSelectInput(session, "project", choices = c("None: everyone can see it" = "none", setNames(p$id, p$name)),
                        selected = if (isTRUE(current() %in% p$id)) current() else "none")
    })
    model <- reactive(if (is.null(input$model)) MODELS[1] else input$model)
    output$about_model <- renderUI(p(class = "text-muted small", model_about(model(), country_of(standard))))
    # The standard baseline comes with what the range needs
    output$range_choice <- renderUI(if (!nzchar(grouping())) div(
      checkboxInput(ns("range"), "Also solve it with weaker and stronger responses", TRUE, width = "100%"),
      p(class = "text-muted small", "This shows how far the results depend on the settings of investors, trade and migrants. It takes three times as long.")))
    outputOptions(output, "range_choice", suspendWhenHidden = FALSE)
    closure_server(input, session, model)
    observeEvent(input$copy, {
      old <- runs()[[req(input$source)]]
      attempt({
        # An earlier scenario can have other regions, sectors or years
        fitted <- fit_changes(folder, old$schedules, old, chosen())
        check_years_left(fitted, years)
        check_schedules(fitted, chosen(), years)
        changes(split_schedules(fitted))
        sources(if (isTRUE(nzchar(old$about))) old$about else character())
        if (isTRUE(attr(fitted, "averaged"))) showNotification(AVERAGED_NOTE, type = "warning", duration = 15)
        show_closure(session, closure_of(old))
        if (!is.null(old$link)) {
          updateNumericInput(session, "fdi_tariff", value = old$link$tariff)
          updateNumericInput(session, "fdi_speed", value = 100 * old$link$speed)
          updateNumericInput(session, "fdi_capital", value = 100 * old$link$new_capital)
        }
      })
    })

    observeEvent(input$add_published, attempt({
      if (!nzchar(input$agreement)) stop("Choose an agreement first")
      name <- names(published_agreements())[match(input$agreement, published_agreements())]
      dataset <- chosen()
      cuts <- published_cuts(input$agreement, mapping_of(dataset), if (has_source(folder)) load_source(file.path(folder, "model", "source")))
      cuts <- cuts[cuts$year <= max(years), ]
      all <- c(changes(), split_schedules(cuts))
      check_schedules(do.call(rbind, all), dataset, years)
      changes(all)
      sources(unique(c(sources(), paste0("Tariff cuts of ", name, " from the agreement's published schedules, weighted by imports in UN Comtrade."))))
      if (isTRUE(attr(cuts, "averaged"))) showNotification(AVERAGED_NOTE, type = "warning", duration = 15)
    }))

    output$explain <- renderUI({
      p(class = "text-muted small", if (input$measure == "tariff") {
        "100% removes the tariff. 50% halves it."
      } else if (input$measure == "fdi") {
        paste("The rise in foreign investment from other parts of the agreement, such as its investment chapter.",
              "It is zero unless you add it. One study of 89 countries finds about 21% for agreements that cover investment, with a wide",
              "margin of error, and the effect only becomes clear after about 15 years (Larch and Yotov, 2025).")
      } else {
        "The fall in costs from other barriers, as a share of the import value. Use your own estimate: the model does not work it out."
      })
    })
    words <- function(trade, fdi) renderText(if (input$measure == "fdi") fdi else trade)
    output$from <- words("Exports from", "Investment from")
    output$to <- words("Exports to", "Investment in")
    output$goods <- words("Products (leave empty for all)", "Sectors (leave empty for all)")
    observeEvent(input$measure, {
      fdi <- input$measure == "fdi"
      updateNumericInput(session, "cut", if (fdi) "Rise in investment (%)" else "Size of the cut (%)",
                         value = c(tariff = 100, trade_cost = 2, fdi = 10)[[input$measure]], max = if (fdi) 500 else 100)
    }, ignoreInit = TRUE)

    observeEvent(input$add, attempt({
      if (!isTRUE(input$cut > 0)) stop("Enter the size of the change")
      if (!isTRUE(input$phase_in >= 1 && input$phase_in %% 1 == 0)) stop("The years to phase in must be a whole number")
      make <- function(exporter, importer) {
        if (input$measure == "tariff") {
          tariff_schedule(exporter, importer, input$products, input$cut / 100, as.integer(input$start), input$phase_in)
        } else if (input$measure == "fdi") {
          fdi_schedule(exporter, importer, input$products, input$cut, as.integer(input$start), input$phase_in)
        } else {
          trade_cost_schedule(exporter, importer, input$products, input$cut, as.integer(input$start), input$phase_in)
        }
      }
      new <- list(make(input$exporter, input$importer))
      if (input$both) new <- c(new, list(make(input$importer, input$exporter)))
      if (max(new[[1]]$year) > max(years)) stop("The phase-in ends after ", max(years), ", the last year of the model")
      all <- c(changes(), new)
      dataset <- chosen()
      check_schedules(do.call(rbind, all), dataset, years)
      changes(all)
      nothing <- without_tariff(dataset, new)
      if (length(nothing)) showNotification(type = "warning", duration = 15, paste0(
        "There is no tariff to cut on ", paste(nothing, collapse = "; "),
        ". This part of the change has no effect. To lower other barriers, use lower trade costs."))
    }))

    output$changes <- DT::renderDT({
      dataset <- chosen()
      rows <- if (length(changes())) lapply(changes(), function(s) {
        products <- unique(s$commodity)
        data.frame(
          Change = change_label(s$measure[1], max(s$cut)),
          From = display(dataset, s$exporter[1]), To = display(dataset, s$importer[1]),
          Products = if (identical(products, "all")) "All" else paste(display(dataset, products), collapse = ", "),
          Years = paste(unique(range(s$year)), collapse = "-"))
      })
      table <- if (is.null(rows)) data.frame(Change = character()) else do.call(rbind, rows)
      DT::datatable(table,
                    rownames = FALSE, fillContainer = FALSE,
                    options = list(dom = "t", ordering = FALSE, pageLength = 200,
                                   language = list(emptyTable = "No changes yet")))
    })
    observeEvent(input$remove, {
      picked <- input$changes_rows_selected
      if (length(picked)) changes(changes()[-picked])
      if (!length(changes())) sources(character())
    })

    refresh <- reactiveVal(0)
    observeEvent(input$run, {
      started <- attempt({
        if (!can(user, "run_scenarios")) stop("Your account cannot run scenarios")
        name <- trimws(input$name)
        if (!nzchar(name) || nchar(name) > 80) stop("Give the scenario a name of up to 80 characters")
        if (!length(changes())) stop("Add at least one change first")
        dataset <- chosen()
        link <- if (is.null(dataset$fdi)) fdi_link() else
          fdi_link(input$fdi_tariff, input$fdi_speed / 100, input$fdi_capital / 100)
        start_job(folder, name, do.call(rbind, changes()), user,
                  if (isTRUE(input$project != "none")) as.integer(input$project), link, model(), grouping(), closure_input(input),
                  about = paste(sources(), collapse = " "), range = model() == "GETAB-D" && !nzchar(grouping()) && !isFALSE(input$range))
        method <- method_name(list(model = model(), closure = closure_input(input)))
        record(folder, user$username, "scenario started", paste0(name, " (", method, ")"))
      })
      if (started) {
        changes(list())
        sources(character())
        updateTextInput(session, "name", value = "")
        refresh(refresh() + 1)
      }
    })

    jobs <- reactive({
      invalidateLater(2000)
      refresh()
      all <- list_jobs(folder)
      all <- all[all$type == "scenario", ]
      utils::head(all[all$user == user$username | can_see(folder, user, all$name), ], 8)
    })
    # Redrawn only when something changes, so the buttons stay clickable
    shown <- reactiveVal()
    observe(if (!identical(jobs(), isolate(shown()))) shown(jobs()))
    job_list(input, output, session, shown, folder, user, "No runs yet")
  })
}

# Draws the user's background runs, with a button to cancel. `shown` is a
# reactive value with rows from list_jobs().
job_list <- function(input, output, session, shown, folder, user, none) {
  ns <- session$ns
  mine <- function(job) user$role == "admin" || job$user == user$username
  output$jobs <- renderUI({
    req(shown())
    if (!nrow(shown())) return(p(class = "text-muted", none))
    lapply(seq_len(nrow(shown())), function(k) {
      job <- shown()[k, ]
      percent <- round(100 * job$progress)
      div(
        class = "mb-3",
        div(class = "d-flex justify-content-between",
            strong(job$name), span(if (job$status == "Running") paste0(percent, "%") else job$status)),
        div(class = "text-muted small", paste0(job$user, ", ", format(job$created, "%d %b %Y %H:%M"))),
        if (job$status == "Running") div(class = "progress", div(class = "progress-bar", style = paste0("width: ", percent, "%"))),
        if (nzchar(job$error)) div(class = "text-danger small", job$error),
        if (job$status == "Running" && mine(job)) {
          tags$button(class = "btn btn-link btn-sm p-0", "Cancel", type = "button",
                      onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("cancel"), job$id))
        }
      )
    })
  })
  observeEvent(input$cancel, {
    job <- list_jobs(folder)
    job <- job[job$id == input$cancel & job$status == "Running", ]
    if (nrow(job) && mine(job)) {
      tryCatch({
        cancel_job(folder, job$id)
        record(folder, user$username, if (job$type == "grouping") "calculation cancelled" else "scenario cancelled", job$name)
      }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
    }
  })
}
