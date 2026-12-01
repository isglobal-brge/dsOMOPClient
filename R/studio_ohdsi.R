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
      shiny::textInput(ns("tool"), "Tool ID", "")),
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
    shiny::observeEvent(input$run, {
      result(.studio_try({
        view <- match.arg(input$view, c("achilles.status", "achilles.catalog", "achilles.analyses",
          "achilles.results", "achilles.distribution", "achilles.heel", "ohdsi.status",
          "ohdsi.tables", "ohdsi.results", "ohdsi.summary"))
        args <- list()
        if (view %in% c("achilles.results", "achilles.distribution")) args$analysis_ids <- .studio_ids(input$ids, optional = FALSE)
        if (view == "achilles.analyses") args$domain <- .studio_text(input$domain)
        if (view == "ohdsi.summary") args$tool_id <- input$tool
        if (view == "ohdsi.results") args <- list(table_name = input$table,
          tool_id = .studio_text(input$tool), columns = .studio_csv(input$columns),
          filters = .studio_json(input$filters), order_by = .studio_text(input$order), limit = as.integer(input$limit))
        .studio_read(state, paste0("ds.omop.", view), args)
      }))
    })
    output$result <- shiny::renderUI(.studio_result_ui(result()))
    .studio_reset_on_sites(state, list(result))
    result
  })
}
