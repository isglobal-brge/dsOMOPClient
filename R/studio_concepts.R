.studio_concepts_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(.studio_card("Search and inspect concepts",
    shiny::div(class = "studio-controls",
      shiny::selectInput(ns("mode"), "Action", c("Search" = "search", "Lookup IDs" = "lookup",
        "Locate in the CDM" = "locate", "Ancestors" = "ancestors", "Descendants" = "descendants",
        "Synonyms" = "synonyms", "Relationships" = "relationships")),
      shiny::textInput(ns("pattern"), "Search text", ""),
      shiny::textInput(ns("ids"), "Concept IDs (comma-separated)", "")),
    shiny::div(class = "studio-controls",
      shiny::textInput(ns("domain"), "Domain (optional)", ""),
      shiny::textInput(ns("vocabulary"), "Vocabulary (optional)", ""),
      shiny::numericInput(ns("limit"), "Search results", 50, min = 1, step = 1),
      shiny::checkboxInput(ns("standard"), "Standard concepts only", TRUE),
      shiny::actionButton(ns("search"), "Load concepts", class = "btn-primary")),
    shiny::uiOutput(ns("result"))),
    .studio_card("Concept picker",
      shiny::selectizeInput(ns("picked"), "Select returned concept IDs", choices = character(), multiple = TRUE),
      shiny::actionButton(ns("add"), "Add selection to basket"),
      shiny::actionButton(ns("clear"), "Clear basket"),
      shiny::uiOutput(ns("basket")),
      .studio_blank("The Builder can save this basket as a named concept set, with descendant, mapped and exclusion options.")))
}

.studio_concepts_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    result <- shiny::reactiveVal(NULL)
    choices <- shiny::reactiveVal(character())
    shiny::observeEvent(input$search, {
      result(.studio_try({
        mode <- match.arg(input$mode, c("search", "lookup", "locate", "ancestors", "descendants", "synonyms", "relationships"))
        args <- if (mode == "search") list(pattern = .studio_text(input$pattern),
          domain = .studio_text(input$domain), vocabulary = .studio_text(input$vocabulary),
          standard_only = isTRUE(input$standard), limit = input$limit) else {
          stats::setNames(list(.studio_ids(input$ids, optional = FALSE)),
            if (mode == "descendants") "ancestor_ids" else "concept_ids")
        }
        .studio_read(state, paste0("ds.omop.concept.", mode), args)
      }))
      choices(.studio_choices(result(), "concept_id"))
      shiny::updateSelectizeInput(session, "picked", choices = choices(), selected = character())
    })
    shiny::observeEvent(input$add, {
      state$concepts <- unique(c(state$concepts, intersect(input$picked, choices())))
    })
    shiny::observeEvent(input$clear, { state$concepts <- character() })
    output$result <- shiny::renderUI(.studio_result_ui(result(), "Enter search text or concept IDs, then load concepts."))
    output$basket <- shiny::renderUI(if (length(state$concepts)) .studio_value_ui(state$concepts) else
      .studio_blank("Your basket is empty. Search for concepts and add a selection."))
    .studio_reset_on_sites(state, list(result))
    list(result = result, choices = choices)
  })
}
