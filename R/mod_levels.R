levels_ui <- function(id, user, years, models = MODELS[1], country = "UAE") {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      selectInput(ns("set"), "Agreement", NULL),
      selectInput(ns("region"), "Region", NULL),
      selectInput(ns("measure"), "Measure", setNames(LEVEL_MEASURES, measure_info(LEVEL_MEASURES)$label)),
      selectInput(ns("year"), "Year", NULL)
    ),
    div(class = "text-muted mb-2",
        "Four levels of one agreement. Each adds one kind of change to the level before:",
        tags$ul(class = "mb-0", Map(function(i, l) tags$li(strong(i), l), LEVELS$id, tolower(LEVELS$label)))),
    uiOutput(ns("note")),
    bslib::card(bslib::card_header("Checks"), uiOutput(ns("verdict")), DT::DTOutput(ns("checks"), fill = FALSE)),
    bslib::card(full_screen = TRUE, plotly::plotlyOutput(ns("path"), height = 360)),
    bslib::card(bslib::card_header("Change from baseline, and percentage points added by each level"),
                DT::DTOutput(ns("table"), fill = FALSE)),
    if (can(user, "run_scenarios")) bslib::card(
      bslib::card_header("Run the four levels of an agreement"),
      selectInput(ns("source"), "Use the tariff cuts of this scenario", NULL, width = "100%"),
      bslib::layout_columns(
        fill = FALSE,
        numericInput(ns("goods"), "S2: fall in trade costs for goods (%)", 2, 0, 99, 0.5, width = "100%"),
        numericInput(ns("services"), "S3: fall in trade costs for services (%)", 3, 0, 99, 0.5, width = "100%"),
        numericInput(ns("investment"), "S4: rise in investment (%)", 21, 0, 500, 1, width = "100%")),
      bslib::layout_columns(
        fill = FALSE,
        selectInput(ns("start"), "First year of S2 to S4", years, width = "100%"),
        numericInput(ns("phase_in"), "Years to phase in", 5, 1, 30, 1, width = "100%"),
        selectInput(ns("project"), "Project", NULL, width = "100%")),
      selectInput(ns("model"), "Model", model_choices(models), width = "100%"),
      conditionalPanel("input.model != 'GETAB-D'", ns = ns, closure_inputs(ns, country)),
      textInput(ns("name"), "Name of the agreement", width = "100%"),
      p(class = "text-muted small",
        "The 2% and 3% are examples only, so enter your own estimates. The 21% is an average for agreements that cover",
        "investment, with a wide margin of error (Larch and Yotov, 2025). S3 is the case without it. A level that you already have is not run again. Four runs take about 6 to",
        "15 minutes with GTAP-RD and longer with GDyn or GETAB-D, and you can leave this page while they work. Their progress is in New scenario, under Runs."),
      div(actionButton(ns("run"), "Run the four levels", class = "btn-primary"))
    )
  )
}

# `runs` holds the scenarios to show and `all` every scenario the user can see
levels_server <- function(id, folder, user, dataset, years, runs, all = runs,
                          projects = reactive(list_projects(folder, user)), current = reactive(""), groupings = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    standard <- dataset
    sets <- reactive(level_sets(runs()))
    observeEvent(sets(), {
      n <- names(sets())
      updateSelectInput(session, "set", choices = n, selected = if (isTRUE(input$set %in% n)) input$set else n[1])
    })
    set <- reactive({
      validate(need(length(sets()) > 0, "There are no scenarios here with all four levels yet."))
      req(sets()[[req(input$set)]])
    })
    observeEvent(set(), {
      first <- set()$S1
      keep <- function(old, options) if (isTRUE(old %in% options)) old else options[1]
      regions <- unique(c(intersect(names(country_of(first)), agreement_regions(first)), agreement_regions(first), run_regions(first)))
      years <- rev(first$years)
      updateSelectInput(session, "region", choices = choices(first, regions), selected = keep(input$region, regions))
      updateSelectInput(session, "year", choices = years, selected = keep(input$year, years))
    })
    output$note <- renderUI({
      run <- set()$S4
      div(class = "alert alert-warning", strong(paste0("Model: ", method_name(run), ". ")),
          paste(c(grouping_sentence(run), run$note, run$about), collapse = " "))
    })
    checks <- reactive(level_checks(set(), as.integer(req(input$year))))
    output$verdict <- renderUI({
      bad <- sum(!checks()$Passed)
      if (!bad) return(p(class = "mb-0", strong(sprintf("All %d checks passed for %s.", nrow(checks()), input$year))))
      p(class = "mb-0", strong(sprintf("%d of %d checks did not pass for %s.", bad, nrow(checks()), input$year)),
        "Find out why before you use these results.")
    })
    output$checks <- DT::renderDT({
      d <- checks()
      d$Passed <- ifelse(d$Passed, "Yes", "No")
      DT::formatStyle(
        DT::datatable(d, rownames = FALSE, fillContainer = FALSE, options = list(dom = "t", ordering = FALSE, pageLength = 50)),
        "Passed", fontWeight = "bold", color = DT::styleEqual(c("Yes", "No"), c("#1B8A4B", "#D04A3A")))
    })
    output$path <- plotly::renderPlotly({
      req(input$region, input$measure)
      d <- level_effects(set(), input$region, input$measure)
      validate(need(!is.null(d), "These scenarios have no figures for this measure."))
      d$series <- factor(paste0(d$level, ": ", LEVELS$suffix[match(d$level, LEVELS$id)]), paste0(LEVELS$id, ": ", LEVELS$suffix))
      line_chart(d, paste0(measure_info(input$measure)$label, ", ", display(set()$S1, input$region)))
    })
    output$table <- DT::renderDT({
      req(input$region, input$year)
      DT::datatable(level_table(set(), input$region, as.integer(input$year)), rownames = FALSE, fillContainer = FALSE,
                    options = list(dom = "t", ordering = FALSE, columnDefs = list(list(className = "text-end", targets = 1:7))))
    })
    if (!can(user, "run_scenarios")) return()

    closure_server(input, session, reactive(if (is.null(input$model)) MODELS[1] else input$model))
    known <- reactive(c(standard$name, groupings()$dataset))
    sources <- reactive(Filter(function(run) run$dataset %in% known() && any(run$schedules$measure == "tariff"), all()))
    observeEvent(sources(), {
      n <- names(sources())
      updateSelectInput(session, "source", choices = n, selected = if (isTRUE(input$source %in% n)) input$source else n[1])
    })
    observeEvent(input$source, {
      run <- req(sources()[[input$source]])
      parties <- agreement_regions(run)
      updateSelectInput(session, "start", selected = min(run$schedules$year[run$schedules$measure == "tariff"]))
      updateTextInput(session, "name", value = if (length(parties) == 2) {
        country <- country_of(run)
        paste(c(if (names(country) %in% parties) country, display(run, setdiff(parties, names(country)))), collapse = "-")
      } else "")
    })
    observeEvent(list(projects(), current()), {
      p <- projects()
      updateSelectInput(session, "project", choices = c("None: everyone can see it" = "none", setNames(p$id, p$name)),
                        selected = if (isTRUE(current() %in% p$id)) current() else "none")
    })
    observeEvent(input$run, tryCatch({
      source <- req(sources()[[input$source]])
      # The levels have the regions and sectors of the scenario they start from
      grouping <- groupings()$id[match(source$dataset, groupings()$dataset)]
      if (!isTRUE(nzchar(grouping))) grouping <- ""
      dataset <- if (nzchar(grouping)) grouping_dataset(folder, grouping) else standard
      tariffs <- source$schedules[source$schedules$measure == "tariff", ]
      n <- run_levels(folder, input$name, tariffs, source$name, user, dataset, years, all(),
                        input$goods, input$services, input$investment, as.integer(input$start), input$phase_in,
                        if (isTRUE(input$project != "none")) as.integer(input$project),
                      model = if (is.null(input$model)) MODELS[1] else input$model,
                      grouping = grouping, closure = closure_input(input))
      pairs <- unique(tariffs[c("exporter", "importer")])
      if (!is.null(dataset$fdi) && !sum(vapply(seq_len(nrow(pairs)), function(k) {
        sum(dataset$fdi[, pairs$exporter[k], pairs$importer[k]])
      }, 0))) {
        showNotification("The data has no FDI between these partners, so S4 will be the same as S3.", type = "warning", duration = 15)
      }
      showNotification(sprintf("Started %d %s. The progress is in New scenario, under Runs.", n, if (n == 1) "run" else "runs"),
                       duration = 15)
    }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 15)))
  })
}

# Runs the levels that nobody has run yet, two at a time when nothing else is
# running. Returns the number of runs started.
run_levels <- function(folder, name, tariffs, source, user, dataset, years, runs, goods, services, investment,
                         start, phase_in, project = NULL, link = fdi_link(), model = MODELS[1], grouping = "", closure = closure_choice()) {
  if (!can(user, "run_scenarios")) stop("Your account cannot run scenarios")
  name <- trimws(name)
  if (!nzchar(name) || nchar(name) > 50) stop("Give the agreement a name of up to 50 characters")
  if (!isTRUE(phase_in >= 1 && phase_in %% 1 == 0)) stop("The years to phase in must be a whole number")
  levels <- agreement_levels(tariffs, dataset, goods, services, investment, start, phase_in)
  check_schedules(levels$S4, dataset, years)
  if (max(levels$S4$year) > max(years)) stop("The phase-in ends after ", max(years), ", the last year of the model")
  have <- vapply(levels, function(s) {
    any(vapply(runs, function(run) run$dataset == dataset$name && model_name(run) == model && (has_own_fdi(run) || identical(run$link, link)) &&
                 identical(closure_of(run), closure) &&
                 identical(level_parts(run$schedules, services_of(run)), level_parts(s, services_of(dataset))), NA))
  }, NA)
  if (all(have)) stop("You already have all four levels of this agreement")
  method <- method_name(list(model = model, closure = closure))
  parts <- lapply(which(!have), function(k) list(
    name = sprintf("%s%s, S%d %s", name, if (method == MODELS[1]) "" else paste0(", ", method), k, LEVELS$suffix[k]), schedules = levels[[k]],
    about = level_about(k, source, goods, services, investment, start, phase_in)))
  jobs <- free_jobs(folder)
  # The first and last together, so that both halves take about as long
  half <- if (jobs > 1 && length(parts) > 1) (seq_along(parts) %/% 2) %% 2 else rep(0, length(parts))
  for (p in unname(split(parts, half))) {
    ids <- paste(sub("^.*, (S[1-4]) .*$", "\\1", vapply(p, `[[`, "", "name")), collapse = " and ")
    start_parts(folder, paste0(name, ", ", ids), p, user, project, link, model, grouping, closure)
  }
  for (p in parts) record(folder, user$username, "scenario started", p$name)
  length(parts)
}
