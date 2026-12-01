.studio_domains <- function() {
  c("condition_occurrence", "drug_exposure", "measurement", "observation",
    "procedure_occurrence", "visit_occurrence", "device_exposure", "death",
    "observation_period", "condition_era", "drug_era", "dose_era")
}

.studio_overview_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::actionButton(ns("refresh"), "Load overview", class = "btn-primary"),
    .studio_card("People", shiny::uiOutput(ns("people"))),
    .studio_card("Sex", shiny::uiOutput(ns("sex"))),
    .studio_card("Age at cohort entry",
      .studio_blank("Choose an existing cohort for its protected age distribution. The cohort defines the reference date."),
      shiny::div(class = "studio-controls",
        shiny::textInput(ns("cohort"), "Cohort ID or table", ""),
        shiny::actionButton(ns("load_age"), "Load age distribution")),
      shiny::uiOutput(ns("age"))),
    .studio_card("People and records by domain",
      shiny::uiOutput(ns("coverage")),
      shiny::div(class = "studio-controls",
        shiny::selectizeInput(ns("domains"), "Domains", .studio_domains(),
          selected = .studio_domains()[1:6], multiple = TRUE),
        shiny::actionButton(ns("load_domains"), "Load record counts")),
      shiny::uiOutput(ns("records"))),
    .studio_card("Connection status", shiny::uiOutput(ns("status")))
  )
}

.studio_overview_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    results <- shiny::reactiveValues(people = NULL, sex = NULL, coverage = NULL,
                                    status = NULL, age = NULL, records = NULL)
    shiny::observeEvent(input$refresh, {
      shiny::withProgress(message = "Loading protected overview", {
        results$status <- .studio_try(.studio_read(state, "ds.omop.status"))
        results$people <- .studio_try(.studio_read(state, "ds.omop.table.stats", list(table = "person")))
        results$sex <- .studio_try(.studio_read(state, "ds.omop.value.counts",
          list(table = "person", column = "gender_concept_id")))
        results$coverage <- .studio_try(.studio_read(state, "ds.omop.domain.coverage"))
      })
    })
    shiny::observeEvent(input$load_age, {
      results$age <- .studio_try({
        cohort <- .studio_text(input$cohort)
        if (is.null(cohort)) stop("Enter a cohort ID or table to define age at cohort entry.")
        .studio_read(state, "ds.omop.distribution", list(cohort = cohort, metric = "age"))
      })
    })
    shiny::observeEvent(input$load_domains, {
      results$records <- stats::setNames(lapply(input$domains, function(table) {
        .studio_try(.studio_read(state, "ds.omop.table.stats", list(table = table)))
      }), input$domains)
    })
    for (name in c("people", "sex", "coverage", "status", "age")) local({
      key <- name
      output[[key]] <- shiny::renderUI(.studio_result_ui(results[[key]]))
    })
    output$records <- shiny::renderUI({
      shiny::tagList(lapply(names(results$records), function(name) {
        shiny::tags$details(open = TRUE, shiny::tags$summary(name),
                           .studio_result_ui(results$records[[name]]))
      }))
    })
    shiny::observeEvent(state$sites, {
      for (name in names(shiny::isolate(shiny::reactiveValuesToList(results)))) results[[name]] <- NULL
    }, ignoreInit = TRUE, priority = 100)
    results
  })
}
