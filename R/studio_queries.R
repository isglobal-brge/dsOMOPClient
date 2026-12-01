.studio_queries_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(.studio_card("Query library and analysis catalog",
    .studio_blank("The current public analysis catalog includes the query library, Achilles analyses and OHDSI results. Each entry declares its inputs and protected execution route."),
    shiny::div(class = "studio-controls",
      shiny::textInput(ns("domain"), "Domain filter (optional)", ""),
      shiny::actionButton(ns("catalog"), "Load catalog"),
      shiny::selectizeInput(ns("name"), "Analysis", character()),
      shiny::actionButton(ns("details"), "Show definition")),
    shiny::uiOutput(ns("definition")),
    shiny::textAreaInput(ns("params"), "Parameters (JSON object)", "{}", rows = 5, width = "100%"),
    shiny::div(class = "studio-controls",
      shiny::textInput(ns("cohort"), "Cohort ID or table (optional)", ""),
      shiny::textInput(ns("tables"), "Published tables for scope (comma-separated)", ""),
      shiny::selectInput(ns("combine"), "Combine scopes", c("union", "intersect")),
      shiny::textInput(ns("newobj"), "Output name (catalog loaders only)", ""),
      shiny::actionButton(ns("run"), "Run analysis", class = "btn-primary"))),
    .studio_card("Results", shiny::uiOutput(ns("result"))),
    .studio_card("Catalog", shiny::uiOutput(ns("catalog_result"))))
}

.studio_queries_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    catalog <- shiny::reactiveVal(NULL)
    definition <- shiny::reactiveVal(NULL)
    result <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$catalog, {
      catalog(.studio_try(.studio_read(state, "ds.omop.analysis.list", list(domain = .studio_text(input$domain)))))
      shiny::updateSelectizeInput(session, "name", choices = .studio_choices(catalog(), "name"))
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
    output$catalog_result <- shiny::renderUI(.studio_result_ui(catalog()))
    output$definition <- shiny::renderUI(.studio_result_ui(definition()))
    output$result <- shiny::renderUI(.studio_result_ui(result()))
    .studio_reset_on_sites(state, list(catalog, definition, result))
    list(catalog = catalog, definition = definition, result = result)
  })
}
