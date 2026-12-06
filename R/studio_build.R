# Edits are transactions on the public recipe object. The advanced editor uses
# the package's lossless serializers, retaining fields the forms do not edit.

.studio_import_recipe <- function(text, format = "json") {
  .studio_document(text, format, function(file) {
    switch(format, json = recipe_import_json(file), yaml = recipe_import_yaml(file),
      circe = {
        pop <- recipe_import_circe(file)
        omop_recipe(populations = pop, outputs = omop_output("cohort", rows = pop$id, format = "membership"))
      }, stop("Unsupported recipe format."))
  })
}

.studio_document <- function(text, format, reader) {
  if (format != "yaml" && !isTRUE(jsonlite::validate(text))) {
    stop("Enter a JSON document, not a local path or URL.", call. = FALSE)
  }
  # Public importers accept either text or a file name. Always supply our own
  # temporary file, so browser text can never select an arbitrary local file.
  file <- tempfile(fileext = paste0(".", format))
  on.exit(unlink(file), add = TRUE)
  writeLines(text, file, useBytes = TRUE)
  reader(file)
}

.studio_export_recipe <- function(recipe, format) {
  switch(format, json = recipe_export_json(recipe), yaml = recipe_export_yaml(recipe),
         stop("Choose JSON or YAML."))
}

.studio_bound <- function(x) {
  if (is.null(.studio_text(x))) return(NULL)
  value <- suppressWarnings(as.numeric(x))
  if (length(value) != 1L || !is.finite(value) || value != trunc(value)) stop("Window bounds must be integer days or blank.")
  value
}

# These are local recipe declarations, never data inferred from a site.
.studio_parameter_choices <- function(recipe, type) {
  switch(type,
    event = unique(c(names(recipe$events), names(recipe$intervals))),
    concept_set = names(recipe_concept_sets(recipe)), character()) %||% character()
}

.studio_unbound_message <- function(recipe) {
  params <- recipe_params(recipe)
  required <- Filter(function(p) is.null(p$default), params)
  if (!length(required)) return(NULL)
  labels <- vapply(required, function(p) paste0(p$name, " (", gsub("_", " ", p$type), ")"), "")
  references <- vapply(required, function(p) p$type %in% c("event", "concept_set"), logical(1))
  paste0("Unbound parameters: ", paste(labels, collapse = ", "), ". ",
    if (any(references)) paste0("Declare the required event or concept set in Compose. ",
      "Then open Full recipe, select each definition under Template parameters, ",
      "and choose Bind selected definitions. ") else "Open Full recipe and enter the required values under Template parameters. ",
    if (any(!references) && any(references)) "Enter the other required parameter values in the same card. ",
    "Bind all required parameters before preparing a plan or executing.")
}

.studio_parameter_table <- function(params) {
  data.frame(Parameter = vapply(params, `[[`, "", "name"),
    Type = vapply(params, function(p) gsub("_", " ", p$type), ""),
    Status = vapply(params, function(p) if (is.null(p$default)) "Unbound \u2014 required" else
      paste0("Default: ", if (is.atomic(p$default)) paste(p$default, collapse = ", ") else
        "declared in recipe"), ""),
    Description = vapply(params, function(p) p$description %||% "", ""),
    stringsAsFactors = FALSE)
}

.studio_parameters_ui <- function(recipe, ns) {
  params <- recipe_params(recipe)
  if (!length(params)) return(.studio_blank("This recipe has no remaining template parameters."))
  refs <- Filter(function(p) p$type %in% c("event", "concept_set"), params)
  shiny::tagList(
    if (!is.null(.studio_unbound_message(recipe))) .studio_blank(.studio_unbound_message(recipe)) else
      .studio_blank("All required parameters are bound. The remaining parameters use the defaults below unless you replace them."),
    .studio_table_ui(.studio_parameter_table(params)),
    if (length(refs)) shiny::div(class = "studio-controls", lapply(refs, function(p) {
      choices <- .studio_parameter_choices(recipe, p$type)
      shiny::div(shiny::selectInput(ns(paste0("binding_", p$name)),
        paste0(p$name, " \u2014 declared ", gsub("_", " ", p$type)),
        choices = c("Choose a definition" = "", stats::setNames(choices, choices))),
        if (!length(choices)) .studio_blank(paste0("No ", gsub("_", " ", p$type),
          " is declared yet. Add one in Compose, then return here.")))
    })),
    if (length(refs)) shiny::actionButton(ns("bind_selected"), "Bind selected definitions"))
}

# Keep the public validator's full reason available, while presenting a Studio
# action outside the R-call disclosure. The underlying error is never ignored.
.studio_recipe_capture <- function(expr, code = NULL) {
  result <- .studio_capture(force(expr), code = code)
  if (is.null(result$error)) return(result)
  raw <- result$error
  message <- gsub("(?:dsOMOPClient::)?[[:alnum:]_.]+\\([^()]*\\):[[:space:]]*", "", raw, perl = TRUE)
  replacements <- c("recipe_bind()" = "parameter binding", "recipe_to_plan()" = "plan preparation",
    "omop_event()" = "a declared event", "omop_era()" = "a declared interval",
    "omop_concept_set()" = "a declared concept set", "omop_window()" = "a time window",
    "omop_unit()" = "an explicit unit conversion", "omop_where()" = "an event condition",
    "omop_param()" = "a parameter declaration")
  for (name in names(replacements)) message <- gsub(name, replacements[[name]], message, fixed = TRUE)
  message <- gsub("\\b(?:an|a) (a|an) ", "\\1 ", message, perl = TRUE)
  if (grepl("\\b(v1|v2|IR)\\b|language-2|[[:alnum:]_.]+\\(", message, perl = TRUE)) {
    message <- "This recipe could not be prepared. Check its definitions and parameters in Compose or Full recipe. Technical details are available under R call."
  }
  result$error <- message
  result$code <- paste(c(code, paste0("# ", strsplit(raw, "\n", fixed = TRUE)[[1L]])), collapse = "\n")
  result
}

.studio_recipe_explain_ui <- function(recipe) {
  pending <- .studio_unbound_message(recipe)
  if (!is.null(pending)) return(shiny::div(class = "alert alert-info", role = "status", pending))
  result <- .studio_recipe_capture(recipe_explain(recipe, offline = TRUE),
    "dsOMOPClient::recipe_explain(recipe, offline = TRUE)")
  if (!is.null(result$error)) return(.studio_result_ui(result))
  lines <- result$value$text
  lines[grepl('^Use detail = "semantics"', lines)] <-
    "Open Full recipe to inspect variables, time windows and all rules."
  shiny::tagList(
    lapply(result$warnings, function(w) shiny::div(class = "alert alert-warning", w)),
    shiny::h4("Recipe overview"),
    lapply(lines[lines != "Recipe overview"], shiny::p),
    .studio_code_ui(result$code))
}

.studio_build_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(shiny::uiOutput(ns("feedback")),
    bslib::navset_card_tab(
      bslib::nav_panel("Compose",
        .studio_card("Variables",
          shiny::div(class = "studio-controls",
            shiny::textInput(ns("var_name"), "Name", "age"),
            shiny::selectInput(ns("var_kind"), "Variable", c("Age bands" = "age", "Sex" = "sex",
              "Event measure" = "event", "Clinical score" = "score")),
            shiny::dateInput(ns("age_date"), "Age reference date", value = Sys.Date()),
            shiny::selectInput(ns("score"), "Score", c("charlson", "chads2", "chadsvasc", "dcsi", "hfrs"))),
          shiny::tags$details(shiny::tags$summary("Event and reducer"),
            shiny::div(class = "studio-controls",
              shiny::selectInput(ns("var_table"), "Table", .studio_domains()),
              shiny::textInput(ns("var_concepts"), "Concept IDs (blank = all)", ""),
              shiny::textInput(ns("var_column"), "Value column (optional)", ""),
              shiny::selectInput(ns("reducer"), "Reducer", c("binary", "count", "first_value", "last_value",
                "mean", "min", "max", "sum", "n_distinct", "sd", "cv", "slope", "time_since")),
              shiny::textInput(ns("start"), "Window start (days; blank = unbounded)", "-365"),
              shiny::textInput(ns("end"), "Window end (days; blank = unbounded)", "0"))),
          shiny::actionButton(ns("add_variable"), "Add variable")),
        .studio_card("Concept sets and events",
          shiny::div(class = "studio-controls",
            shiny::textInput(ns("set_name"), "Concept set name", "concepts"),
            shiny::textInput(ns("set_ids"), "IDs (blank uses picker basket)", ""),
            shiny::textInput(ns("exclude"), "Exclude IDs", ""),
            shiny::checkboxInput(ns("descendants"), "Include descendants", FALSE),
            shiny::checkboxInput(ns("mapped"), "Include mapped", FALSE),
            shiny::actionButton(ns("add_set"), "Add concept set")),
          shiny::div(class = "studio-controls",
            shiny::textInput(ns("event_name"), "Event name", "event"),
            shiny::selectInput(ns("event_table"), "Event table", .studio_domains()),
            shiny::textInput(ns("event_set"), "Named concept set (optional)", ""),
            shiny::actionButton(ns("add_event"), "Add event"))),
        .studio_card("Populations and filters",
          shiny::div(class = "studio-controls",
            shiny::textInput(ns("pop_name"), "Population name", "study"),
            shiny::textInput(ns("parent"), "Parent (optional)", "base"),
            shiny::textInput(ns("index_event"), "Index event name (optional)", ""),
            shiny::textInput(ns("cohort_id"), "Or cohort definition ID", ""),
            shiny::actionButton(ns("add_population"), "Add population")),
          shiny::div(class = "studio-controls",
            shiny::textInput(ns("filter_id"), "Filter name", "eligibility"),
            shiny::selectInput(ns("filter_kind"), "Require", c("Has event" = "has", "Has no event" = "has_not",
              "Age range" = "age", "Sex" = "sex", "Prior observation" = "prior", "Follow-up" = "followup")),
            shiny::textInput(ns("filter_event"), "Event name", "event"),
            shiny::numericInput(ns("min_age"), "Minimum age", 18, min = 0),
            shiny::numericInput(ns("max_age"), "Maximum age", 100, min = 0),
            shiny::selectInput(ns("sex"), "Sex", c("F", "M")),
            shiny::numericInput(ns("days"), "Observation days", 365, min = 0),
            shiny::actionButton(ns("add_filter"), "Add filter"))),
        .studio_card("Outputs and publication",
          shiny::div(class = "studio-controls",
            shiny::textInput(ns("out_name"), "Output name", "baseline"),
            shiny::textInput(ns("rows"), "Population / rows", "base"),
            shiny::selectInput(ns("out_format"), "Format", c("wide", "long", "list", "survival", "person_period")),
            shiny::selectInput(ns("grain"), "Grain", c("person", "episode", "event")),
            shiny::textInput(ns("variables"), "Variable names (blank = all)", ""),
            shiny::textAreaInput(ns("out_options"), "Output options (JSON)", "{}", rows = 3),
            shiny::actionButton(ns("add_output"), "Add / replace output")),
          shiny::div(class = "studio-controls",
            shiny::selectInput(ns("publish_mode"), "Publication roots", c("All outputs" = "all", "Selected outputs" = "selected", "None (private inputs)" = "none")),
            shiny::textInput(ns("publish_names"), "Published output names", ""),
            shiny::actionButton(ns("set_publish"), "Set publication"))),
        .studio_card("Remove a definition",
          shiny::div(class = "studio-controls",
            shiny::selectInput(ns("remove_kind"), "Kind", c("variable", "filter", "population", "output", "concept_set", "event", "interval")),
            shiny::textInput(ns("remove_name"), "Name", ""),
            shiny::actionButton(ns("remove"), "Remove definition")),
          .studio_blank("Use the full recipe editor to change existing definitions, nested conditions, intervals, blocks, dates, numeric or categorical declarations."))),
      bslib::nav_panel("Full recipe",
        .studio_card("Template parameters",
          shiny::uiOutput(ns("parameters")),
          shiny::tags$details(shiny::tags$summary("Enter parameter values as JSON"),
            .studio_blank('Use a JSON object with parameter names, for example {"lookback":180}. Event and concept set names can be selected above.'),
            shiny::textAreaInput(ns("bindings"), "Parameter values (JSON object)", "{}"),
            shiny::actionButton(ns("bind"), "Bind parameter values"))),
        shiny::div(class = "studio-controls",
          shiny::selectInput(ns("format"), "Format", c("JSON" = "json", "YAML" = "yaml")),
          shiny::fileInput(ns("upload"), "Import recipe", accept = c(".json", ".yaml", ".yml")),
          shiny::downloadButton(ns("download"), "Save recipe")),
        .studio_blank("Apply the text before previewing or executing. Imports and form edits update the entire document. R code is generated for use in your own R session."),
        shiny::textAreaInput(ns("document"), "Recipe document", "", rows = 24, width = "100%"),
        shiny::actionButton(ns("apply"), "Apply document", class = "btn-primary"),
        shiny::tags$details(shiny::tags$summary("Recipe scope"),
          shiny::textInput(ns("scope_cohort"), "Scope cohort (optional)", ""),
          shiny::textInput(ns("scope_tables"), "Scope published tables (comma-separated)", ""),
          shiny::selectInput(ns("scope_combine"), "Combine scopes", c("union", "intersect")),
          shiny::actionButton(ns("scope"), "Apply scope"))),
      bslib::nav_panel("Plan and code",
        shiny::uiOutput(ns("explain")),
        shiny::uiOutput(ns("graph")),
        shiny::uiOutput(ns("plan_download_control")),
        shiny::uiOutput(ns("plan")),
        shiny::uiOutput(ns("lint")),
        shiny::tags$details(shiny::tags$summary("R call"), shiny::verbatimTextOutput(ns("code"))),
        shiny::downloadButton(ns("code_download"), "Save R script")),
      if (.studio_library_available()) bslib::nav_panel("Recipe library", .studio_library_ui(ns("library"))),
      bslib::nav_panel("ATLAS exchange",
        .studio_blank("The public Circe bridge checks the supported subset. Unsupported expressions are refused with their reason."),
        shiny::selectInput(ns("atlas_mode"), "Document", c("Circe cohort" = "circe", "OHDSI concept sets" = "sets")),
        shiny::textInput(ns("atlas_population"), "Population to export", "base"),
        shiny::textAreaInput(ns("atlas_text"), "ATLAS JSON", "{}", rows = 15, width = "100%"),
        shiny::actionButton(ns("atlas_import"), "Import JSON"),
        shiny::actionButton(ns("atlas_export"), "Export JSON"),
        shiny::actionButton(ns("atlas_check"), "Check support"),
        shiny::uiOutput(ns("atlas_result")))
    ))
}

.studio_build_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    .studio_library_server("library", state)
    feedback <- shiny::reactiveVal(NULL)
    atlas <- shiny::reactiveVal(NULL)
    edit <- function(expr) {
      attempt <- .studio_recipe_capture(force(expr))
      if (is.null(attempt$error)) {
        state$recipe <- attempt$value
        feedback(list(value = paste("Recipe updated.", .studio_unbound_message(state$recipe) %||%
          "Preview before execution."), warnings = attempt$warnings))
      } else feedback(attempt)
    }
    shiny::observeEvent(input$add_variable, edit({
      variable <- switch(input$var_kind,
        age = omop_age(reference_date = as.character(input$age_date), bands = TRUE),
        sex = omop_sex(), score = omop_score(input$score),
        event = omop_variable(name = input$var_name,
          event = omop_event(input$var_table, .studio_ids(input$var_concepts)),
          reducer = omop_reduce(input$reducer, value = .studio_text(input$var_column),
            window = omop_window(.studio_bound(input$start), .studio_bound(input$end)))),
        stop("Choose a variable kind."))
      variable <- omop_recipe(variables = stats::setNames(list(variable), input$var_name))$variables[[input$var_name]]
      recipe_add_variable(state$recipe, variable)
    }))
    shiny::observeEvent(input$add_set, edit({
      ids <- .studio_text(input$set_ids) %||% paste(state$concepts, collapse = ",")
      recipe_add_concept_set(state$recipe, omop_concept_set(.studio_ids(ids, optional = FALSE),
        descendants = isTRUE(input$descendants), mapped = isTRUE(input$mapped),
        exclude = .studio_ids(input$exclude), name = input$set_name))
    }))
    shiny::observeEvent(input$add_event, edit(recipe_add_event(state$recipe,
      omop_event(input$event_table, .studio_text(input$event_set), name = input$event_name))))
    shiny::observeEvent(input$add_population, edit({
      source <- .studio_text(input$index_event)
      cohort <- .studio_ids(input$cohort_id, multiple = FALSE)
      if (!is.null(source) && !is.null(cohort)) stop("Choose one index: an event or a cohort.")
      index <- if (!is.null(cohort)) omop_index(list(cohort_definition_id = cohort), select = "all") else
        if (!is.null(source)) omop_index(source) else NULL
      recipe_add_population(state$recipe, omop_population(input$pop_name,
        parent_id = .studio_text(input$parent), index = index))
    }))
    shiny::observeEvent(input$add_filter, edit({
      filter <- switch(input$filter_kind,
        has = omop_has(input$filter_event), has_not = omop_has_not(input$filter_event),
        age = omop_age_is(input$min_age, input$max_age),
        sex = omop_filter_sex(input$sex), prior = omop_observed(before = input$days),
        followup = omop_observed(after = input$days), stop("Choose a filter."))
      recipe_add_filter(state$recipe, filter, id = input$filter_id)
    }))
    shiny::observeEvent(input$add_output, edit(recipe_add_output(state$recipe,
      omop_output(input$out_name, rows = input$rows, format = input$out_format,
        grain = input$grain, variables = .studio_csv(input$variables), options = .studio_json(input$out_options)))))
    shiny::observeEvent(input$set_publish, edit({
      publish <- switch(input$publish_mode, all = NULL, none = character(),
        selected = .studio_csv(input$publish_names) %||% character(), stop("Choose publication roots."))
      recipe_set_publish(state$recipe, publish)
    }))
    shiny::observeEvent(input$remove, edit({
      kind <- match.arg(input$remove_kind, c("variable", "filter", "population", "output", "concept_set", "event", "interval"))
      do.call(.studio_public(paste0("recipe_remove_", kind)), list(state$recipe, input$remove_name))
    }))
    shiny::observeEvent(list(state$recipe, input$format), {
      shiny::updateTextAreaInput(session, "document", value = .studio_export_recipe(state$recipe, input$format %||% "json"))
    })
    shiny::observeEvent(input$apply, edit(.studio_import_recipe(input$document, input$format)))
    shiny::observeEvent(input$upload, edit({
      format <- if (grepl("\\.ya?ml$", input$upload$name, ignore.case = TRUE)) "yaml" else "json"
      .studio_import_recipe(paste(readLines(input$upload$datapath, warn = FALSE), collapse = "\n"), format)
    }))
    shiny::observeEvent(input$bind, edit(do.call(recipe_bind, c(list(state$recipe), .studio_json(input$bindings)))))
    shiny::observeEvent(input$bind_selected, edit({
      params <- Filter(function(p) p$type %in% c("event", "concept_set"), recipe_params(state$recipe))
      bindings <- list()
      for (p in params) {
        value <- .studio_text(input[[paste0("binding_", p$name)]])
        if (is.null(value)) next
        if (!value %in% .studio_parameter_choices(state$recipe, p$type)) {
          stop("Choose a declared ", gsub("_", " ", p$type), " for parameter '", p$name,
            "'. Add the definition in Compose if it is missing.", call. = FALSE)
        }
        bindings[[p$name]] <- value
      }
      if (!length(bindings)) stop("Select at least one declared definition under Template parameters.", call. = FALSE)
      do.call(recipe_bind, c(list(state$recipe), bindings))
    }))
    shiny::observeEvent(input$scope, edit(recipe_set_scope(state$recipe,
      cohort = .studio_text(input$scope_cohort), tables = .studio_csv(input$scope_tables), combine = input$scope_combine)))
    shiny::observeEvent(input$atlas_import, edit({
      if (input$atlas_mode == "circe") .studio_import_recipe(input$atlas_text, "circe") else {
        .studio_document(input$atlas_text, "json", function(file)
          recipe_import_concept_sets(state$recipe, file))
      }
    }))
    shiny::observeEvent(input$atlas_export, {
      atlas(.studio_capture(if (input$atlas_mode == "circe") recipe_export_circe(state$recipe,
        population_id = input$atlas_population) else recipe_export_concept_sets(state$recipe)))
      if (is.null(atlas()$error)) shiny::updateTextAreaInput(session, "atlas_text", value = atlas()$value)
    })
    shiny::observeEvent(input$atlas_check, {
      atlas(.studio_capture(.studio_document(input$atlas_text, "json", recipe_circe_check)))
    })
    output$feedback <- shiny::renderUI(if (is.null(feedback()))
      .studio_blank("Compose a recipe or load a template from Recipe library.") else .studio_result_ui(feedback()))
    output$atlas_result <- shiny::renderUI(if (is.null(atlas()))
      .studio_blank("Import, export or check an ATLAS document to see its result.") else .studio_result_ui(atlas()))
    output$parameters <- shiny::renderUI(.studio_parameters_ui(state$recipe, session$ns))
    output$explain <- shiny::renderUI(.studio_recipe_explain_ui(state$recipe))
    prepared <- shiny::reactive({
      if (!is.null(.studio_unbound_message(state$recipe))) return(NULL)
      .studio_recipe_capture(recipe_to_plan(state$recipe, version = 2L),
        "dsOMOPClient::recipe_to_plan(recipe, version = 2L)")
    })
    output$plan <- shiny::renderUI({
      result <- prepared()
      if (is.null(result) || !is.null(result$error)) return(NULL)
      result$value <- unclass(result$value)
      shiny::tags$details(shiny::tags$summary("Full plan"), .studio_result_ui(result))
    })
    output$graph <- shiny::renderUI({
      plan <- prepared()
      if (is.null(plan)) return(NULL)
      if (!is.null(plan$error)) .studio_result_ui(plan) else .studio_plan_graph_ui(plan$value)
    })
    output$plan_download_control <- shiny::renderUI({
      plan <- prepared()
      if (is.null(plan) || !is.null(plan$error)) return(shiny::tags$button(
        type = "button", class = "btn btn-default", disabled = TRUE,
        title = "Complete the required parameters and check the recipe first.", "Save plan JSON"))
      shiny::downloadButton(session$ns("plan_download"), "Save plan JSON")
    })
    output$lint <- shiny::renderUI({
      if (!is.null(.studio_unbound_message(state$recipe))) return(NULL)
      shiny::tags$details(shiny::tags$summary("Checks and defaults"),
        .studio_result_ui(.studio_recipe_capture(recipe_lint(state$recipe), "dsOMOPClient::recipe_lint(recipe)")))
    })
    output$code <- shiny::renderText(recipe_to_code(state$recipe))
    output$download <- shiny::downloadHandler(
      filename = function() paste0("recipe.", input$format),
      content = function(file) writeLines(.studio_export_recipe(state$recipe, input$format), file))
    output$plan_download <- shiny::downloadHandler(filename = "plan.json", content = function(file)
      ds.omop.plan.save(recipe_to_plan(state$recipe, version = 2L), file, format = "json"))
    output$code_download <- shiny::downloadHandler(filename = "recipe.R",
      content = function(file) writeLines(c("library(dsOMOPClient)", recipe_to_code(state$recipe),
        paste0("outputs <- recipe_execute(recipe, datasources = conns, symbol = ",
          deparse(state$symbol), ")")), file))
    list(feedback = feedback, atlas = atlas)
  })
}
