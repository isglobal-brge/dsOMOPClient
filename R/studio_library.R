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
    .studio_blank("After loading a template, declare its required events and concept sets in Compose, then bind them under Template parameters in Full recipe."),
    shiny::tags$details(shiny::tags$summary("Optional parameter values"),
      shiny::textAreaInput(ns("bindings"), "Parameter values (JSON object)", "{}", rows = 4)),
    shiny::actionButton(ns("create"), "Replace builder with template"),
    shiny::uiOutput(ns("feedback")), shiny::uiOutput(ns("catalog")))
}

.studio_library_description_ui <- function(result) {
  if (is.null(result)) return(.studio_blank("Choose a template and select Describe template to review its inputs and outputs."))
  x <- result$value
  if (!is.null(result$error) || !inherits(x, "omop_recipe_library_description")) return(.studio_result_ui(result))
  summary <- result
  summary$code <- NULL
  summary$value <- list(Template = x$title, Summary = x$summary,
    Version = x$template_version, Category = x$category, Publishes = x$publish)
  used <- c("title", "summary", "template_version", "category", "publish", "parameters",
    "unresolved_parameters", "defaults", "template", "expanded_template", "documentation", "shared_semantics")
  # The complete public description remains inspectable. Constructor examples
  # and technical documentation belong with their reproducible R call.
  documentation <- paste0("# ", strsplit(paste(x$documentation, x$shared_semantics,
    sep = "\n\n"), "\n", fixed = TRUE)[[1L]])
  shiny::tagList(
    .studio_result_ui(summary),
    shiny::h5("Template parameters"),
    if (length(x$parameters)) .studio_table_ui(.studio_parameter_table(x$parameters)) else
      .studio_blank("This template has no parameters."),
    .studio_blank(if (length(x$unresolved_parameters)) paste0("Required inputs: ",
      paste(x$unresolved_parameters, collapse = ", "), ". Load the template, then bind these in Full recipe.") else
        "All template parameters have defaults. Review them before execution."),
    shiny::tags$details(shiny::tags$summary("Requirements, output schema and provenance"),
      .studio_value_ui(x[setdiff(names(x), used)])),
    .studio_code_ui(paste(c(result$code, "", "# Template recipe", x$expanded_template,
      "", "# Documentation and shared policies", documentation), collapse = "\n")))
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
      description(.studio_try({
        if (is.null(.studio_text(input$id))) stop("List templates and choose one to describe.", call. = FALSE)
        .studio_read(state, "recipe_library_describe",
          list(id = input$id, version = .studio_text(input$version)))
      }))
    })
    shiny::observeEvent(input$create, {
      answer <- .studio_recipe_capture({
        if (is.null(.studio_text(input$id))) stop("List templates and choose one to load.", call. = FALSE)
        template <- .studio_read(state, "recipe_library_instantiate",
          list(id = input$id, version = .studio_text(input$version)))
        if (!is.null(template$error)) stop(template$error)
        do.call(recipe_bind, c(list(template$value), .studio_json(input$bindings %||% "{}")))
      })
      if (is.null(answer$error)) {
        state$recipe <- answer$value
        feedback(list(value = paste("Template loaded.", .studio_unbound_message(state$recipe) %||%
          "All required parameters are bound. Review the plan and the outputs selected for publication.")))
      } else feedback(answer)
    })
    output$catalog <- shiny::renderUI(if (is.null(catalog()))
      .studio_blank("List templates to browse the recipe library.") else
        if (is.data.frame(catalog()$value) && !nrow(catalog()$value))
          .studio_blank("No templates match this search.") else .studio_result_ui(catalog()))
    output$description <- shiny::renderUI(.studio_library_description_ui(description()))
    output$feedback <- shiny::renderUI(if (is.null(feedback())) NULL else .studio_result_ui(feedback()))
    list(catalog = catalog, description = description, feedback = feedback)
  })
}
