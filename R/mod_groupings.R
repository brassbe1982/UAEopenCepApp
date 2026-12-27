# The page where users put GTAP's regions and sectors together their own way

groupings_ui <- function(id, user) {
  ns <- NS(id)
  if (!can(user, "run_scenarios")) return(NULL)
  editor <- function(part, title, help) bslib::nav_panel(
    title,
    p(class = "text-muted small mt-2", help),
    DT::DTOutput(ns(part), fill = FALSE),
    bslib::layout_columns(
      col_widths = c(6, 3, 3), fill = FALSE, class = "align-items-end mt-3",
      selectizeInput(ns(paste0(part, "_group")), "Put the selected rows in this group (choose one or type a new name)", NULL,
                     options = list(create = TRUE), width = "100%"),
      div(class = "mb-3", actionButton(ns(paste0(part, "_move")), "Put in the group", class = "w-100")),
      div(class = "mb-3", actionButton(ns(paste0(part, "_split")), "Each on its own", class = "w-100"))))
  bslib::layout_columns(
    col_widths = c(4, 8),
    div(
      bslib::card(
        bslib::card_header("Regions and sectors to choose from"),
        uiOutput(ns("list")),
        p(class = "text-muted small", "Everyone who can run scenarios can use these in New scenario. Scenarios with different regions or",
          "sectors cannot be put side by side or share a report.")),
      bslib::card(bslib::card_header("Calculations"), uiOutput(ns("jobs")))
    ),
    bslib::card(
      bslib::card_header("Make your own"),
      bslib::layout_columns(
        col_widths = c(8, 4), fill = FALSE, class = "align-items-end",
        selectInput(ns("from"), "Start from", NULL, width = "100%"),
        div(class = "mb-3", actionButton(ns("load"), "Load", class = "w-100"))),
      bslib::navset_underline(
        editor("regions", "Regions", "GTAP has 141 regions. Click rows to select them, then choose their group. Search to find a country."),
        editor("sectors", "Sectors", "GTAP has 65 sectors. Keep goods and services in different groups."),
        bslib::nav_panel(
          "Files", p(class = "text-muted small mt-2", "Download the two lists, change the group names in the column label with Excel, save them as CSV, and bring them back."),
          bslib::layout_columns(fill = FALSE,
            div(downloadButton(ns("save_regions"), "Regions (CSV)"), fileInput(ns("read_regions"), "Bring back regions", accept = ".csv")),
            div(downloadButton(ns("save_sectors"), "Sectors (CSV)"), fileInput(ns("read_sectors"), "Bring back sectors", accept = ".csv"))))),
      uiOutput(ns("summary")),
      textInput(ns("name"), "Name of your regions and sectors", width = "100%"),
      div(actionButton(ns("start"), "Prepare the models", class = "btn-primary")),
      p(class = "text-muted small", "The platform puts the data together and works out the baseline for each model. That takes from 1 minute",
        "with a few regions to about 30 minutes with 40 regions. You can leave this page while it works."))
  )
}

groupings_server <- function(id, folder, user) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    if (!can(user, "run_scenarios")) return()
    attempt <- function(code) {
      tryCatch({ force(code); TRUE }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 15)
        FALSE
      })
    }
    code_of <- c(regions = "region", sectors = "sector")
    draft <- reactiveVal(read_mapping())
    refresh <- reactiveVal(0)
    groupings <- reactivePoll(3000, session, function() c(refresh(), groupings_state(folder)), function() list_groupings(folder))

    observeEvent(groupings(), {
      g <- groupings()
      updateSelectInput(session, "from", choices = grouping_choices(g),
                        selected = selected_grouping(input$from, g))
    })
    observeEvent(input$load, attempt({
      from <- chosen_grouping(input$from, groupings())
      draft(if (nzchar(from)) grouping_about(folder, from)$mapping else read_mapping())
    }))

    lapply(names(code_of), function(part) {
      code <- code_of[[part]]
      output[[part]] <- DT::renderDT({
        x <- draft()[[part]]
        shown <- data.frame(x$name, factor(x$label, unique(x$label)))
        names(shown) <- c(if (part == "regions") "GTAP region" else "GTAP sector", "Group")
        DT::datatable(shown, rownames = FALSE, fillContainer = FALSE, filter = "top",
                      options = list(pageLength = 10, dom = "tip", stateSave = FALSE))
      })
      observeEvent(draft(), {
        labels <- unique(draft()[[part]]$label)
        updateSelectizeInput(session, paste0(part, "_group"), choices = c("", sort(labels)), selected = "")
      })
      picked <- function() {
        rows <- input[[paste0(part, "_rows_selected")]]
        if (!length(rows)) stop("Select one or more rows in the table first")
        rows
      }
      observeEvent(input[[paste0(part, "_move")]], attempt({
        d <- draft()
        d[[part]] <- put_in_group(d[[part]], code, picked(), input[[paste0(part, "_group")]])
        draft(d)
      }))
      observeEvent(input[[paste0(part, "_split")]], attempt({
        d <- draft()
        for (k in picked()) d[[part]] <- put_in_group(d[[part]], code, k, d[[part]]$name[k])
        draft(d)
      }))
      output[[paste0("save_", part)]] <- downloadHandler(
        filename = function() paste0(part, ".csv"),
        content = function(file) write.csv(draft()[[part]], file, row.names = FALSE, fileEncoding = "UTF-8"))
      observeEvent(input[[paste0("read_", part)]], attempt({
        d <- draft()
        d[[part]] <- read_group_file(input[[paste0("read_", part)]]$datapath, code, d[[part]])
        draft(d)
      }))
    })

    output$summary <- renderUI({
      d <- draft()
      n <- c(regions = length(unique(d$regions$region)), sectors = length(unique(d$sectors$sector)))
      wrong <- tryCatch({ check_grouping(d); NULL }, error = conditionMessage)
      div(class = paste("alert", if (is.null(wrong)) "alert-secondary" else "alert-danger"),
          strong(sprintf("%d regions and %d sectors. ", n[["regions"]], n[["sectors"]])), wrong)
    })

    observeEvent(input$start, {
      if (attempt({
        start_grouping(folder, user, input$name, draft())
        record(folder, user$username, "regions and sectors started", trimws(input$name))
      })) {
        updateTextInput(session, "name", value = "")
        refresh(refresh() + 1)
      }
    })

    output$list <- renderUI(lapply(seq_len(nrow(groupings())), function(k) {
      g <- groupings()[k, ]
      about <- if (nzchar(g$id)) grouping_about(folder, g$id)
      ready <- models_in(folder, g$id)
      failed <- if (nzchar(g$id)) MODELS[file.exists(file.path(grouping_path(folder, g$id), paste0(tolower(MODELS), "-error.txt")))]
      # Made before the platform had all its models
      missing <- setdiff(models_in(folder), c(ready, failed))
      div(class = "mb-3",
          strong(g$name), div(class = "text-muted small", paste0(
            g$regions, " regions, ", g$sectors, " sectors", if (nzchar(g$id)) paste0(", by ", g$user, ", ", format(g$created, "%d %b %Y")))),
          div(class = "small", paste(c(
            paste0("Ready for ", and_list(ready), "."), if (length(failed)) paste(and_list(failed), "found no solution with this choice."),
            if (length(missing)) paste0("Made without ", and_list(missing), ". Load it and prepare the models under a new name to add that.")), collapse = " ")),
          if (!is.null(about) && may_delete_grouping(user, about)) tags$button(
            class = "btn btn-link btn-sm p-0", "Delete", type = "button",
            onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("delete"), g$id)))
    }))
    observeEvent(input$delete, {
      req(input$delete %in% groupings()$id, nzchar(input$delete))
      showModal(modalDialog(
        title = "Delete these regions and sectors?",
        paste0("\"", grouping_about(folder, input$delete)$name, "\" can then no longer be used for new scenarios. Scenarios that were run with it stay."),
        footer = tagList(modalButton("Keep"), actionButton(ns("delete_now"), "Delete", class = "btn-danger"))))
    })
    observeEvent(input$delete_now, {
      attempt(delete_grouping(folder, user, input$delete))
      removeModal()
      refresh(refresh() + 1)
    })

    jobs <- reactive({
      invalidateLater(2000)
      refresh()
      all <- list_jobs(folder)
      utils::head(all[all$type == "grouping", ], 5)
    })
    shown <- reactiveVal()
    observe(if (!identical(jobs(), isolate(shown()))) shown(jobs()))
    job_list(input, output, session, shown, folder, user, "None yet")
  })
}

groupings_state <- function(folder) {
  f <- Sys.glob(file.path(folder, "groupings", "*", c("about.rds", "baseline.rds", "gdyn", "gdyn-error.txt", "getab-d", "getab-d-error.txt")))
  paste(f, file.mtime(f))
}

# Moves rows to a group, by its name. A name that is new makes a new group.
put_in_group <- function(x, code, rows, name) {
  name <- trimws(name)
  if (!nzchar(name)) stop("Choose a group or type a new name")
  if (nchar(name) > 60) stop("A group's name can have up to 60 characters")
  same <- which(tolower(x$label) == tolower(name) & !seq_len(nrow(x)) %in% rows)
  if (length(same)) {
    x[[code]][rows] <- x[[code]][same[1]]
    x$label[rows] <- x$label[same[1]]
  } else {
    # The standard code of a country or sector stays, so that earlier scenarios fit
    first <- read_mapping()[[paste0(code, "s")]]
    known <- first[[code]][match(tolower(name), tolower(first$label))]
    others <- unique(x[[code]][-rows])
    x[[code]][rows] <- if (!is.na(known) && !known %in% others) known else group_codes(name, others)
    x$label[rows] <- name
  }
  x
}

# A list that the user edited: the same GTAP codes, with other groups
read_group_file <- function(path, code, now) {
  x <- utils::read.csv(path, encoding = "UTF-8", colClasses = "character")
  if (!all(c("gtap", "label") %in% names(x))) stop("The file needs the columns gtap and label")
  if (!setequal(x$gtap, now$gtap) || anyDuplicated(x$gtap)) stop("The file must list each GTAP code once, as in the downloaded one")
  x <- x[match(now$gtap, x$gtap), ]
  out <- now
  out$label <- trimws(x$label)
  if (any(!nzchar(out$label))) stop("Every row needs a group name in the column label")
  # The names decide the groups. Codes are kept where they fit, and made where they do not.
  labels <- unique(out$label)
  first <- read_mapping()[[paste0(code, "s")]]
  codes <- first[[code]][match(labels, first$label)]
  for (k in which(is.na(codes))) codes[k] <- group_codes(labels[k], codes[!is.na(codes)])
  out[[code]] <- codes[match(out$label, labels)]
  out
}
