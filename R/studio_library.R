# Optional integration with the recipe-library job. Only the exported discovery
# and instantiation functions are used; no catalogue files or private fields.
.studio_library_available <- function() {
  all(c("recipe_library_list", "recipe_library_describe", "recipe_library_instantiate") %in%
        getNamespaceExports("dsOMOPClient"))
}

.studio_library_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(shiny::div(class = "studio-controls",
    shiny::textInput(ns("query"), "Search templates", ""),
    shiny::actionButton(ns("search"), "List templates"),
    shiny::selectInput(ns("id"), "Template", character()),
    shiny::textInput(ns("version"), "Version (blank = current)", ""),
    shiny::actionButton(ns("describe"), "Describe template")),
    shiny::uiOutput(ns("description")),
    shiny::textAreaInput(ns("bindings"), "Parameter values (JSON object; optional)", "{}", rows = 4),
    shiny::actionButton(ns("create"), "Replace builder with template"),
    shiny::uiOutput(ns("feedback")), shiny::uiOutput(ns("catalog")))
}

.studio_library_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    catalog <- shiny::reactiveVal(NULL)
    description <- shiny::reactiveVal(NULL)
    feedback <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$search, {
      catalog(.studio_try(.studio_read(state, "recipe_library_list", list(query = .studio_text(input$query)))))
      shiny::updateSelectInput(session, "id", choices = .studio_choices(catalog(), "id"))
    })
    shiny::observeEvent(input$describe, {
      description(.studio_try(.studio_read(state, "recipe_library_describe",
        list(id = input$id, version = .studio_text(input$version)))))
    })
    shiny::observeEvent(input$create, {
      answer <- .studio_try({
        template <- .studio_read(state, "recipe_library_instantiate",
          list(id = input$id, version = .studio_text(input$version)))
        if (!is.null(template$error)) stop(template$error)
        .studio_capture(do.call(recipe_bind, c(list(template$value), .studio_json(input$bindings))))
      })
      if (is.null(answer$error)) {
        state$recipe <- answer$value
        feedback(list(value = "Template loaded. Review its parameters, plan and publication roots."))
      } else feedback(answer)
    })
    output$catalog <- shiny::renderUI(.studio_result_ui(catalog()))
    output$description <- shiny::renderUI(.studio_result_ui(description()))
    output$feedback <- shiny::renderUI(.studio_result_ui(feedback()))
    list(catalog = catalog, description = description, feedback = feedback)
  })
}
