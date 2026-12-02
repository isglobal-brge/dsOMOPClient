.studio_execute_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(.studio_card("Preview and execute",
    .studio_blank("Execution publishes protected objects on the connected servers. The returned names and publication status appear below. Use Explore to tabulate published factors."),
    shiny::div(class = "studio-controls",
      shiny::selectInput(ns("source"), "Definition", c("Builder recipe" = "recipe", "Uploaded plan" = "plan")),
      shiny::div(class = "studio-wide",
        shiny::fileInput(ns("plan_file"), "Plan JSON / YAML", width = "100%", accept = c(".json", ".yaml", ".yml"))),
      shiny::selectInput(ns("output_mode"), "Storage", c("Server memory" = "memory", "Server staging" = "staged")),
      shiny::selectInput(ns("on_small_site"), "If a site cannot publish", c("Refuse" = "error", "Skip refused sites" = "skip")),
      shiny::selectInput(ns("small_categories"), "Small categories", c("Keep for protected analysis" = "keep", "Make missing" = "missing"))),
    shiny::textAreaInput(ns("out"), "Output names (JSON object; blank uses recipe names)", "", rows = 2),
    shiny::div(class = "studio-controls",
      shiny::actionButton(ns("validate"), "Validate"),
      shiny::actionButton(ns("preview"), "Preview"),
      shiny::actionButton(ns("run"), "Execute on servers", class = "btn-primary"))),
    .studio_card("Validation / preview", shiny::uiOutput(ns("preview_result"))),
    .studio_card("Published outputs", shiny::uiOutput(ns("result"))),
    .studio_card("Uploaded plan", shiny::uiOutput(ns("plan"))))
}

.studio_execute_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    result <- shiny::reactiveVal(NULL)
    preview <- shiny::reactiveVal(NULL)
    plan <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$plan_file, {
      # Use the uploaded path only; plan.load detects format by extension.
      ext <- if (grepl("\\.ya?ml$", input$plan_file$name, ignore.case = TRUE)) ".yaml" else ".json"
      file <- tempfile(fileext = ext)
      on.exit(unlink(file), add = TRUE)
      file.copy(input$plan_file$datapath, file)
      plan(.studio_capture(ds.omop.plan.load(file)))
      result(NULL); preview(NULL)
    })
    definition <- function() {
      if (identical(input$source, "plan")) {
        if (is.null(plan()) || !is.null(plan()$error)) stop("Upload a valid plan first.")
        list(plan = plan()$value)
      } else {
        unbound <- .studio_unbound_message(state$recipe)
        if (!is.null(unbound)) stop(unbound, call. = FALSE)
        list(recipe = state$recipe)
      }
    }
    for (action in c("validate", "preview", "run")) local({
      operation <- action
      shiny::observeEvent(input[[operation]], {
        answer <- .studio_try({
          args <- definition()
          name <- if ("recipe" %in% names(args)) paste0("recipe_", if (operation == "run") "execute" else operation) else
            paste0("ds.omop.plan.", if (operation == "run") "execute" else operation)
          if (operation == "run") {
            mapping <- if (is.null(.studio_text(input$out))) NULL else .studio_json(input$out)
            if (length(mapping) && !all(vapply(mapping, function(x) is.character(x) && length(x) == 1L, logical(1)))) {
              stop("Output names must be a JSON object of string values.")
            }
            args <- c(args, list(out = if (length(mapping)) unlist(mapping) else NULL,
              output_mode = input$output_mode %||% "memory",
              on_small_site = input$on_small_site, small_categories = input$small_categories))
          }
          .studio_read(state, name, args)
        })
        if (operation == "run") result(answer) else preview(answer)
      })
    })
    output$result <- shiny::renderUI(.studio_publication_ui(result()))
    output$preview_result <- shiny::renderUI(.studio_preview_ui(preview()))
    output$plan <- shiny::renderUI(.studio_result_ui(plan(), "Upload a plan file to inspect it here. The Builder recipe is selected by default."))
    shiny::observeEvent(list(state$recipe, input$source), { result(NULL); preview(NULL) }, ignoreInit = TRUE)
    .studio_reset_on_sites(state, list(result, preview))
    list(result = result, preview = preview, plan = plan)
  })
}

.studio_preview_ui <- function(result) {
  if (is.null(result) || !is.null(result$error)) return(.studio_result_ui(result,
    "Validate or preview the current recipe or uploaded plan."))
  x <- result$value
  if (!inherits(x, c("dsomop_result", "dsomop_listing"))) return(.studio_result_ui(result))
  ps <- x$per_site
  sites <- unique(c(result$sites, names(ps)))
  if (!length(sites)) return(.studio_result_ui(result))
  rows <- unlist(lapply(sites, function(site) {
    payload <- ps[[site]]
    valid <- payload$validation$valid
    outcome <- if (isTRUE(valid)) "Valid" else if (identical(valid, FALSE)) "Not valid" else "Unavailable"
    outputs <- names(payload$outputs)
    if (!length(outputs)) outputs <- "None reported"
    lapply(outputs, function(name) {
      output <- payload$outputs[[name]]
      notes <- c(payload$validation$errors, payload$validation$warnings,
        output$n_persons_unavailable_reason)
      data.frame(Site = site, Validation = outcome, Output = name,
        People = .studio_cell(if (identical(output$n_persons_available, FALSE)) NULL else output$n_persons),
        Notes = if (length(notes)) paste(unique(notes), collapse = "; ") else "No validation messages.",
        check.names = FALSE)
    })
  }), recursive = FALSE)
  .studio_summary_ui(result, shiny::tagList(
    .studio_table_ui(do.call(rbind, rows)),
    .studio_blank("Validation checks the plan. Preview does not publish outputs; person counts may be unavailable.")),
    "Full validation and preview details")
}

.studio_publication_ui <- function(result) {
  if (is.null(result) || !is.null(result$error)) return(.studio_result_ui(result,
    "Execute a validated recipe or plan to publish outputs."))
  x <- result$value
  # A named character mapping is the public API's complete ordinary execution
  # result. Other runs return actual inventories per site, including NULL skips.
  sites <- result$sites
  if (is.character(x)) {
    if (!length(sites)) sites <- "Selected sites"
    ps <- stats::setNames(rep(list(x), length(sites)), sites)
  } else {
    ps <- if (inherits(x, c("dsomop_result", "dsomop_listing"))) x$per_site else x
    if (!is.list(ps)) return(.studio_result_ui(result))
    sites <- unique(c(sites, names(ps)))
  }
  if (!length(sites)) return(.studio_result_ui(result))
  rows <- unlist(lapply(sites, function(site) {
    inventory <- ps[[site]]
    handles <- list()
    if (is.character(inventory)) {
      handles <- lapply(seq_along(inventory), function(i) list(
        output = names(inventory)[i] %||% "Output", symbol = inventory[[i]]))
    } else if (is.list(inventory)) {
      for (root in names(inventory)) {
        for (component in inventory[[root]]) {
          if (is.list(component) && is.character(component$symbol) && length(component$symbol) == 1L)
            handles[[length(handles) + 1L]] <- list(output = root, symbol = component$symbol)
        }
      }
    }
    handles <- Filter(function(handle) !is.na(handle$symbol) && nzchar(handle$symbol), handles)
    if (!length(handles)) return(list(data.frame(Site = site, Status = "Not released / unavailable",
      Output = "None returned", `Published name` = "None returned", check.names = FALSE)))
    lapply(handles, function(handle) data.frame(Site = site, Status = "Published",
      Output = handle$output, `Published name` = handle$symbol, check.names = FALSE))
  }), recursive = FALSE)
  .studio_summary_ui(result, shiny::tagList(.studio_table_ui(do.call(rbind, rows)),
    .studio_blank("In Explore, choose Published factor table and enter the published name to tabulate its factors.")),
    "Full publication details")
}
