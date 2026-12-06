.studio_ohdsi_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(.studio_card("OHDSI tools",
    .studio_blank("Availability and disclosure decisions come from the public readers. A refused or unsupported analysis is shown with its reason."),
    shiny::div(class = "studio-controls",
      shiny::selectInput(ns("view"), "View", c("Achilles status" = "achilles.status",
        "Achilles catalog" = "achilles.catalog", "Achilles analyses" = "achilles.analyses",
        "Achilles counts" = "achilles.results", "Achilles distributions" = "achilles.distribution",
        "Achilles Heel" = "achilles.heel", "OHDSI status" = "ohdsi.status",
        "OHDSI tables" = "ohdsi.tables", "OHDSI results" = "ohdsi.results", "OHDSI tool summary" = "ohdsi.summary")),
      shiny::textInput(ns("ids"), "Analysis IDs (comma-separated)", "1"),
      shiny::textInput(ns("domain"), "Analysis domain (optional)", ""),
      shiny::textInput(ns("table"), "Result table", ""),
      shiny::selectizeInput(ns("tool"), "Tool", character()),
      shiny::uiOutput(ns("tool_hint"))),
    shiny::tags$details(shiny::tags$summary("Result table options"),
      shiny::textInput(ns("columns"), "Columns (comma-separated; blank = defaults)", ""),
      shiny::textAreaInput(ns("filters"), "Filters (JSON object)", "{}", rows = 3),
      shiny::textInput(ns("order"), "Order by (optional)", ""),
      shiny::numericInput(ns("limit"), "Rows", 100, min = 1, step = 1)),
    shiny::actionButton(ns("run"), "Load results", class = "btn-primary")),
    .studio_card("Results", shiny::uiOutput(ns("result"))))
}

.studio_ohdsi_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    result <- shiny::reactiveVal(NULL)
    tool_status <- shiny::reactiveVal(NULL)
    tool_choices <- shiny::reactive({ .studio_tool_choices(tool_status()) })
    shiny::observeEvent(list(input$view, state$sites), {
      if (!isTRUE(input$view %in% c("ohdsi.summary", "ohdsi.results"))) return()
      tool_status(.studio_try(.studio_read(state, "ds.omop.ohdsi.status")))
      choices <- tool_choices()
      selected <- if (isTRUE(input$tool %in% unname(choices))) input$tool else if (length(choices)) unname(choices[[1L]]) else character()
      shiny::updateSelectizeInput(session, "tool", choices = choices, selected = selected)
    }, ignoreNULL = TRUE)
    output$tool_hint <- shiny::renderUI({
      if (!isTRUE(input$view %in% c("ohdsi.summary", "ohdsi.results"))) return(NULL)
      if (!is.null(tool_status()$error)) return(.studio_result_ui(tool_status()))
      .studio_blank(if (length(tool_choices()))
        "Choose a recognized tool. Tools without result tables still have an availability summary."
        else "No tools were reported by the selected sites.")
    })
    shiny::observeEvent(input$run, {
      result(.studio_try({
        view <- match.arg(input$view, c("achilles.status", "achilles.catalog", "achilles.analyses",
          "achilles.results", "achilles.distribution", "achilles.heel", "ohdsi.status",
          "ohdsi.tables", "ohdsi.results", "ohdsi.summary"))
        args <- list()
        if (view %in% c("achilles.results", "achilles.distribution")) args$analysis_ids <- .studio_ids(input$ids, optional = FALSE)
        if (view == "achilles.analyses") args$domain <- .studio_text(input$domain)
        if (view == "ohdsi.summary") {
          tool <- .studio_text(input$tool)
          if (is.null(tool) || !tool %in% unname(tool_choices()))
            stop("Choose a tool from the list before loading its summary.", call. = FALSE)
          args$tool_id <- tool
        }
        if (view == "ohdsi.results") args <- list(table_name = input$table,
          tool_id = .studio_text(input$tool), columns = .studio_csv(input$columns),
          filters = .studio_json(input$filters), order_by = .studio_text(input$order), limit = as.integer(input$limit))
        answer <- .studio_read(state, paste0("ds.omop.", view), args)
        answer$view <- view
        answer
      }))
    })
    output$result <- shiny::renderUI(.studio_ohdsi_result_ui(result()))
    .studio_reset_on_sites(state, list(result))
    result
  })
}

.studio_ohdsi_result_ui <- function(result) {
  if (is.null(result) || !is.null(result$error) ||
      !isTRUE(result$view %in% c("achilles.status", "ohdsi.status", "ohdsi.summary")))
    return(.studio_result_ui(result, "Choose an OHDSI view and load its results."))
  ps <- result$value$per_site
  sites <- unique(c(result$sites, names(ps)))
  if (!length(sites)) return(.studio_result_ui(result))
  rows <- unlist(lapply(sites, function(site) {
    payload <- ps[[site]]
    entries <- if (result$view == "ohdsi.status" && length(payload)) payload else list(payload)
    lapply(entries, function(tool) {
      available <- tool$available
      tables <- tool$n_tables
      if (is.null(tables) && !is.null(tool$tables)) tables <- if (is.data.frame(tool$tables)) nrow(tool$tables) else length(tool$tables)
      row <- data.frame(Site = site,
        Tool = tool$tool_name %||% tool$tool_id %||% if (result$view == "achilles.status") "Achilles" else "Not reported",
        Availability = if (isTRUE(available)) "Available" else if (identical(available, FALSE)) "No result tables" else "Unavailable",
        `Result tables` = .studio_cell(tables), check.names = FALSE)
      if (result$view == "achilles.status") row$Analyses <- .studio_cell(tool$n_analyses)
      row
    })
  }), recursive = FALSE)
  .studio_summary_ui(result, .studio_table_ui(do.call(rbind, rows)), "Full tool availability details")
}

.studio_tool_choices <- function(result) {
  if (is.null(result) || !is.null(result$error)) return(character())
  sites <- result$value$per_site
  ids <- unique(unlist(lapply(sites, names), use.names = FALSE))
  ids <- ids[vapply(ids, function(id) any(vapply(sites, function(site)
    is.list(site[[id]]) && !is.null(site[[id]]$tool_name), logical(1))), logical(1))]
  labels <- vapply(ids, function(id) {
    values <- lapply(sites, `[[`, id)
    title <- Filter(Negate(is.null), lapply(values, `[[`, "tool_name"))[[1L]]
    available <- any(vapply(values, function(x) isTRUE(x$available), logical(1)))
    paste0(title, if (!available) " \u2014 no result tables" else "")
  }, "")
  stats::setNames(ids, labels)
}
