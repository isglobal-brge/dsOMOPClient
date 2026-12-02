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
    empty <- c(people = "Load the overview to see the protected person count.",
      sex = "Load the overview to see recorded sex categories.",
      coverage = "Load the overview to see domain coverage.",
      age = "Enter a cohort and load its age distribution.")
    for (name in names(empty)) local({
      key <- name
      output[[key]] <- shiny::renderUI(.studio_result_ui(results[[key]], empty[[key]]))
    })
    output$status <- shiny::renderUI(.studio_status_ui(results$status))
    output$records <- shiny::renderUI(.studio_record_counts_ui(results$records))
    shiny::observeEvent(state$sites, {
      for (name in names(shiny::isolate(shiny::reactiveValuesToList(results)))) results[[name]] <- NULL
    }, ignoreInit = TRUE, priority = 100)
    results
  })
}

.studio_record_counts_ui <- function(results) {
  if (!length(results)) return(.studio_blank("Choose domains and load their record counts."))
  rows <- list()
  for (domain in names(results)) {
    result <- results[[domain]]
    x <- result$value
    if (!is.null(result$error) || !inherits(x, "dsomop_result")) next
    views <- if (length(x$per_site) == 1L) x$per_site else c(list(Pooled = x$pooled), x$per_site)
    for (site in names(views)) {
      value <- views[[site]]
      rows[[length(rows) + 1L]] <- data.frame(Domain = domain, Site = site,
        People = .studio_cell(value$persons), Records = .studio_cell(value$rows))
    }
  }
  shiny::tagList(
    if (length(rows)) .studio_table_ui(do.call(rbind, rows)),
    lapply(results, function(result) if (!is.null(result$error)) .studio_result_ui(result)),
    .studio_blank("Counts retain the public readers' protection and pooling rules."),
    shiny::tags$details(shiny::tags$summary("Record count details and R calls"),
      lapply(names(results), function(domain) shiny::tags$details(
        shiny::tags$summary(domain), .studio_result_ui(results[[domain]])))))
}
