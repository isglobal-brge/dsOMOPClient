.studio_settings_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(.studio_card("Session settings",
    shiny::uiOutput(ns("site_selector")),
    .studio_blank("Site selection applies to subsequent calls and clears the displayed results. Pooling uses the public readers' strict policy."),
    shiny::actionButton(ns("refresh"), "Inspect connection and disclosure settings"),
    shiny::uiOutput(ns("status")), shiny::uiOutput(ns("disclosure")),
    shiny::actionButton(ns("close"), "Close Studio (keep connections)")),
    .studio_card("R session log", shiny::downloadButton(ns("download"), "Save call log"),
      shiny::uiOutput(ns("history"))))
}

.studio_settings_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    status <- shiny::reactiveVal(NULL)
    disclosure <- shiny::reactiveVal(NULL)
    output$site_selector <- shiny::renderUI({
      if (is.null(state$conns)) return(.studio_blank("Using the OMOP session\u2019s connections. Launch Studio with named connections to select individual sites."))
      shiny::checkboxGroupInput(session$ns("sites"), "Connected sites", names(state$conns),
                                selected = shiny::isolate(state$sites))
    })
    shiny::observeEvent(input$sites, {
      state$sites <- intersect(input$sites, names(state$conns))
    }, ignoreNULL = FALSE, ignoreInit = TRUE, priority = 200)
    shiny::observeEvent(input$refresh, {
      status(.studio_try(.studio_read(state, "ds.omop.status")))
      disclosure(.studio_try(.studio_read(state, "ds.omop.disclosure.settings")))
    })
    output$status <- shiny::renderUI(.studio_status_ui(status(), "Inspect the connection to see site status."))
    output$disclosure <- shiny::renderUI(shiny::tags$details(
      shiny::tags$summary("Disclosure settings and cross-site compatibility"),
      .studio_result_ui(disclosure(), "Inspect disclosure settings to see the active protection rules.")))
    output$history <- shiny::renderUI({
      if (!length(state$history)) return(.studio_blank("No calls recorded yet."))
      shiny::tags$details(shiny::tags$summary(paste("Show", length(state$history), "recorded calls")),
        .studio_value_ui(state$history))
    })
    output$download <- shiny::downloadHandler(filename = "studio-calls.R", content = function(file) {
      lines <- unlist(lapply(state$history, function(entry) c(paste0("# ", entry$time), entry$code, "")), use.names = FALSE)
      writeLines(c("# Use the existing conns object and OMOP session.", lines), file)
    })
    shiny::observeEvent(input$close, shiny::stopApp())
    .studio_reset_on_sites(state, list(status, disclosure))
    list(status = status, disclosure = disclosure)
  })
}
