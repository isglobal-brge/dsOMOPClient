.studio_explore_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    .studio_card("Explore the CDM",
      shiny::div(class = "studio-controls",
        shiny::selectInput(ns("view"), "View", c("Most prevalent concepts" = "prevalence",
          "Tables" = "tables", "Columns" = "columns", "Table statistics" = "stats",
          "Column statistics" = "column_stats", "Value counts" = "values",
          "Concept drilldown" = "drilldown", "Concept summary" = "summary",
          "Cross-tabulation" = "crosstab", "Missingness" = "missingness",
          "Numeric histogram" = "histogram", "Quantiles" = "quantiles",
          "Records over time" = "dates", "Published factor table" = "published")),
        shiny::selectizeInput(ns("table"), "Table", c("person", .studio_domains()),
          selected = "condition_occurrence", options = list(create = TRUE)),
        shiny::actionButton(ns("catalog"), "Load tables / columns")),
      shiny::div(class = "studio-controls",
        shiny::selectizeInput(ns("column"), "Column / cross-tab row", character(), options = list(create = TRUE)),
        shiny::selectizeInput(ns("column2"), "Cross-tab column", character(), options = list(create = TRUE)),
        shiny::textInput(ns("concept"), "Concept ID (optional)", ""),
        shiny::textInput(ns("concept2"), "Second concept ID (cross-tab)", "")),
      shiny::tags$details(shiny::tags$summary("Scope and display options"),
        shiny::div(class = "studio-controls",
          shiny::textInput(ns("cohort"), "Cohort ID or table (optional)", ""),
          shiny::textInput(ns("concept_col"), "Concept column override", ""),
          shiny::textInput(ns("stratify"), "Cross-tab stratum column", ""),
          shiny::selectInput(ns("metric"), "Count", c("Persons" = "persons", "Records" = "records")),
          shiny::numericInput(ns("top"), "Top concepts / values", 20, min = 1, step = 1),
          shiny::numericInput(ns("offset"), "Prevalence offset", 0, min = 0, step = 1),
          shiny::numericInput(ns("bins"), "Histogram bins", 10, min = 2, step = 1),
          shiny::selectInput(ns("granularity"), "Time interval", c("year", "month", "quarter")))),
      shiny::uiOutput(ns("dsbase")),
      shiny::actionButton(ns("run"), "Load results", class = "btn-primary"),
      .studio_blank("Concept columns are categorical. Numeric profilers may refuse them. Omitted categories and blank cells are not zeros.")),
    .studio_card("Results", shiny::uiOutput(ns("result"))),
    shiny::tags$details(shiny::tags$summary("Table and column catalog"),
      shiny::uiOutput(ns("metadata")))
  )
}

.studio_explore_request <- function(input) {
  table <- input$table
  column <- .studio_text(input$column)
  concept <- if (input$view %in% c("column_stats", "values", "summary", "drilldown", "histogram", "quantiles", "crosstab"))
    .studio_ids(input$concept, multiple = input$view == "crosstab") else NULL
  cohort <- .studio_text(input$cohort)
  args <- list(table = table)
  name <- switch(input$view,
    tables = "tables", columns = "columns", stats = "table.stats",
    column_stats = "column.stats", prevalence = "concept.prevalence",
    values = "value.counts", drilldown = "concept.drilldown",
    summary = "concept.summary", crosstab = "crosstab", missingness = "missingness",
    histogram = "value.histogram", quantiles = "value.quantiles", dates = "date.counts",
    published = "table", stop("Choose an exploration view."))
  if (input$view == "tables") args <- list()
  if (input$view %in% c("column_stats", "values", "summary")) args$column <- column
  if (input$view %in% c("column_stats", "values", "summary", "drilldown", "histogram", "quantiles")) {
    args$concept_id <- concept
  }
  if (input$view %in% c("column_stats", "values", "crosstab", "missingness", "histogram", "quantiles", "dates", "prevalence")) {
    args$cohort <- cohort
  }
  if (input$view == "prevalence") args <- c(args, list(
    concept_col = .studio_text(input$concept_col), metric = input$metric,
    top_n = input$top, offset = as.integer(input$offset)))
  if (input$view == "values") args$top_n <- input$top
  if (input$view == "drilldown") args$concept_col <- .studio_text(input$concept_col)
  if (input$view %in% c("drilldown", "summary") && is.null(concept)) stop("Enter a concept ID.")
  if (input$view == "crosstab") args <- c(args, list(row = column,
    col = .studio_text(input$column2), by = input$metric,
    row_concept_id = concept, col_concept_id = .studio_ids(input$concept2),
    stratify_by = .studio_text(input$stratify)))
  if (input$view == "missingness") args$columns <- column
  if (input$view %in% c("histogram", "quantiles")) args$value_col <- column
  if (input$view == "histogram") args$bins <- as.integer(input$bins)
  if (input$view == "dates") args <- c(args, list(date_col = column, granularity = input$granularity))
  if (input$view == "published") args <- list(data = table, column = column,
    by = .studio_text(input$column2), small = "refuse")
  list(name = paste0("ds.omop.", name), args = args)
}

.studio_explore_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    result <- shiny::reactiveVal(NULL)
    tables <- shiny::reactiveVal(NULL)
    columns <- shiny::reactiveVal(NULL)
    dsbase <- shiny::reactive({
      if (!identical(input$view, "published")) return(NULL)
      input$run # Refresh the read-only listing when results are requested.
      .studio_dsbase_status(.studio_sources(state), state$symbol)
    })
    output$dsbase <- shiny::renderUI({
      if (identical(input$view, "published")) .studio_dsbase_ui(dsbase())
    })
    shiny::observeEvent(input$catalog, {
      tables(.studio_try(.studio_read(state, "ds.omop.tables")))
      columns(.studio_try(.studio_read(state, "ds.omop.columns", list(table = input$table))))
      choices <- .studio_choices(tables(), "table_name")
      if (length(choices)) shiny::updateSelectizeInput(session, "table", choices = choices, selected = input$table)
      choices <- .studio_choices(columns(), "column_name")
      for (key in c("column", "column2")) shiny::updateSelectizeInput(session, key,
        choices = choices, selected = if (length(input[[key]]) && input[[key]] %in% choices) input[[key]] else character())
    })
    shiny::observeEvent(input$run, {
      result(.studio_try({
        request <- .studio_explore_request(input)
        .studio_read(state, request$name, request$args, dsbase = dsbase())
      }))
    })
    output$result <- shiny::renderUI(.studio_result_ui(result(), "Choose a view and load its results."))
    output$metadata <- shiny::renderUI(shiny::tagList(
      .studio_result_ui(tables(), "Load tables and columns to browse the catalog."),
      if (!is.null(columns())) .studio_result_ui(columns())))
    .studio_reset_on_sites(state, list(result, tables, columns))
    list(result = result, tables = tables, columns = columns)
  })
}
