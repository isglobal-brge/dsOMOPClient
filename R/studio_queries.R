.studio_queries_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(.studio_card("Query library and analysis catalog",
    .studio_blank("The current public analysis catalog includes the query library, Achilles analyses and OHDSI results. Each entry declares its inputs and reviewed execution route."),
    shiny::div(class = "studio-controls",
      shiny::textInput(ns("domain"), "Domain filter (optional)", ""),
      shiny::actionButton(ns("catalog"), "Load catalog"),
      shiny::div(class = "form-group studio-wide",
        shiny::selectizeInput(ns("name"), "Analysis", character(), width = "100%")),
      shiny::actionButton(ns("details"), "Show definition")),
    shiny::uiOutput(ns("definition")),
    shiny::textAreaInput(ns("params"), "Parameters (JSON object)", "{}", rows = 5, width = "100%"),
    shiny::div(class = "studio-controls",
      shiny::textInput(ns("cohort"), "Cohort ID or table (optional)", ""),
      shiny::textInput(ns("tables"), "Published tables for scope (comma-separated)", ""),
      shiny::selectInput(ns("combine"), "Combine scopes", c("union", "intersect")),
      shiny::textInput(ns("newobj"), "Output name (catalog loaders only)", ""),
      shiny::uiOutput(ns("run_control")))),
    .studio_card("Results", shiny::uiOutput(ns("result"))),
    .studio_card("Catalog", shiny::uiOutput(ns("catalog_result"))))
}

.studio_queries_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    catalog <- shiny::reactiveVal(NULL)
    definition <- shiny::reactiveVal(NULL)
    result <- shiny::reactiveVal(NULL)
    output$run_control <- shiny::renderUI({
      status <- .studio_catalogue_availability(catalog(), input$name)
      blocked <- length(status) && all(status %in%
        c("closed", "preparation_required", "private_only", "interoperability_required"))
      shiny::tagList(
        if (length(status)) .studio_blank(paste("Availability:",
          paste(gsub("_", " ", status), collapse = "; "),
          if (blocked) "\u2014 choose Show definition for the reason.")),
        shiny::actionButton(session$ns("run"), "Run analysis", class = "btn-primary",
          disabled = isTRUE(blocked)))
    })
    shiny::observeEvent(input$catalog, {
      catalog(.studio_try(.studio_read(state, "ds.omop.analysis.list", list(domain = .studio_text(input$domain)))))
      shiny::updateSelectizeInput(session, "name", choices = .studio_choices(catalog(), "name"), server = TRUE)
    })
    shiny::observeEvent(input$details, {
      definition(.studio_try(.studio_read(state, "ds.omop.analysis.get", list(name = input$name))))
    })
    shiny::observeEvent(input$run, {
      result(.studio_try(.studio_read(state, "ds.omop.analysis.run", list(name = input$name,
        params = .studio_json(input$params), cohort = .studio_text(input$cohort),
        tables = .studio_csv(input$tables), scope_combine = input$combine,
        newobj = .studio_text(input$newobj)))))
    })
    output$catalog_result <- shiny::renderUI(.studio_result_ui(catalog(), "Load the catalog to browse available analyses."))
    output$definition <- shiny::renderUI(.studio_result_ui(definition(), "Select an analysis and show its definition."))
    output$result <- shiny::renderUI(.studio_result_ui(result(), "Select an analysis and run it to see results."))
    .studio_reset_on_sites(state, list(catalog, definition, result))
    list(catalog = catalog, definition = definition, result = result)
  })
}

.studio_catalogue_availability <- function(result, name) {
  if (is.null(result) || !is.null(result$error) || !length(name)) return(character())
  x <- result$value
  frames <- if (inherits(x, c("dsomop_result", "dsomop_listing"))) x$per_site else list(x)
  unique(unlist(lapply(frames, function(frame) {
    if (is.data.frame(frame) && all(c("name", "availability") %in% names(frame)))
      as.character(frame$availability[!is.na(frame$name) & frame$name == name])
  }), use.names = FALSE))
}
