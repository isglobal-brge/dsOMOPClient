# Shared public-call boundary and presentation. There is deliberately no local
# pooling, reconstruction of omitted categories, or coercion of missing to zero.

.studio_sources <- function(state) {
  if (is.null(state$conns)) return(NULL)
  if (!length(state$sites)) stop("Select at least one connected site in Settings.", call. = FALSE)
  state$conns[state$sites]
}

.studio_public <- function(name) getExportedValue("dsOMOPClient", name)

.studio_capture <- function(expr, code = NULL, sites = NULL) {
  warnings <- character()
  error <- NULL
  value <- tryCatch(withCallingHandlers(force(expr), warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }), error = function(e) { error <<- conditionMessage(e); NULL })
  list(value = value, error = error, warnings = unique(warnings),
       code = code, sites = sites)
}

.studio_try <- function(expr) {
  tryCatch(force(expr), error = function(e) .studio_capture(stop(e)))
}

.studio_reset_on_sites <- function(state, values) {
  shiny::observeEvent(state$sites, {
    for (value in values) value(NULL)
  }, ignoreInit = TRUE, priority = 100)
}

.studio_read <- function(state, name, args = list()) {
  fn <- .studio_public(name)
  supported <- names(formals(fn))
  if ("symbol" %in% supported) args$symbol <- state$symbol
  if ("datasources" %in% supported) args["datasources"] <- list(.studio_sources(state))
  if ("type" %in% supported && is.null(args$type)) args$type <- "both"
  if ("pooling_policy" %in% supported) args$pooling_policy <- "strict"
  code_args <- args
  if ("recipe" %in% names(args)) code_args$recipe <- as.name("recipe")
  if ("datasources" %in% names(args)) {
    code_args$datasources <- if (is.null(state$conns)) NULL else
      substitute(conns[SITES], list(SITES = state$sites))
  }
  code <- paste(deparse(as.call(c(list(call("::", as.name("dsOMOPClient"),
    as.name(name))), code_args)), width.cutoff = 90L), collapse = "\n")
  if ("recipe" %in% names(args)) code <- paste(recipe_to_code(args$recipe), code, sep = "\n\n")
  result <- .studio_capture(do.call(fn, args), code, state$sites)
  state$history <- c(state$history, list(list(time = as.character(Sys.time()),
    code = code, error = result$error, warnings = result$warnings)))
  result
}

.studio_card <- function(title, ...) {
  bslib::card(bslib::card_header(title), bslib::card_body(...))
}

.studio_blank <- function(text = "Choose an analysis and load its results.") {
  shiny::p(class = "studio-note", text)
}

.studio_cell <- function(x, uncertain_zero = FALSE) {
  if (is.null(x) || !length(x)) return("Not released / unavailable")
  if (is.list(x)) return(paste(vapply(x, .studio_cell, "",
    uncertain_zero = uncertain_zero), collapse = "; "))
  value <- as.character(x) # factors carry concept labels, not integer codes
  value[is.na(x)] <- "Not released / unavailable"
  if (uncertain_zero && is.numeric(x)) {
    value[!is.na(x) & x == 0] <- "Zero / possibly suppressed"
  }
  paste(value, collapse = ", ")
}

.studio_table_ui <- function(x, uncertain_zero = FALSE) {
  if (!nrow(x)) return(.studio_blank("No released rows. Omitted or suppressed categories are not zero."))
  shiny::div(class = "studio-scroll", shiny::tags$table(
    class = "table table-sm table-hover studio-table",
    shiny::tags$thead(shiny::tags$tr(lapply(names(x), shiny::tags$th))),
    shiny::tags$tbody(lapply(seq_len(nrow(x)), function(i) {
      suppressed <- "suppressed" %in% names(x) && isTRUE(x$suppressed[[i]])
      shiny::tags$tr(lapply(x, function(col) {
        value <- if (suppressed) "Suppressed" else .studio_cell(col[[i]], uncertain_zero)
        shiny::tags$td(class = if (grepl("Not released|Suppressed|possibly suppressed", value))
          "studio-missing", value)
      }))
    }))
  ))
}

.studio_factor_table_ui <- function(x) {
  # Earlier publication may already have masked categories, even when this
  # reader used small = "refuse". Its public result has no per-cell marker.
  body <- unclass(x)
  tables <- body$output.list
  body$output.list <- NULL
  shiny::tagList(
    .studio_blank(paste("Published factor counts and proportions come directly from ds.omop.table().",
      "A zero may represent an unused level or a previously suppressed category.",
      "Studio labels these cells 'Zero / possibly suppressed' because the reader cannot distinguish them.")),
    if (identical(attr(x, "small"), "missing")) .studio_blank(
      "This reader also made small categories or cells missing before tabulation, with secondary suppression."),
    if (length(body)) .studio_value_ui(body),
    lapply(seq_along(tables), function(i) {
      name <- names(tables)[[i]]
      shiny::tags$details(open = TRUE, shiny::tags$summary(name),
        .studio_value_ui(tables[[i]], uncertain_zero = grepl("counts|props", name)))
    }))
}

.studio_value_ui <- function(x, uncertain_zero = FALSE) {
  if (is.null(x)) return(shiny::p(class = "studio-missing", "Not released / unavailable"))
  if (inherits(x, "dsomop_table")) return(.studio_factor_table_ui(x))
  if (is.data.frame(x)) return(.studio_table_ui(x, uncertain_zero))
  if (is.array(x)) {
    if (length(dim(x)) == 2L) {
      frame <- as.data.frame.matrix(x)
      frame <- cbind(level = rownames(frame), frame, stringsAsFactors = FALSE)
    } else frame <- as.data.frame.table(x, responseName = "value", stringsAsFactors = FALSE)
    return(.studio_table_ui(frame, uncertain_zero))
  }
  if (inherits(x, c("omop_recipe_explain", "omop_plan", "omop_plan_v2"))) {
    return(shiny::tags$pre(paste(utils::capture.output(print(x)), collapse = "\n")))
  }
  if (is.list(x)) {
    if (!length(x)) return(.studio_blank("No released entries."))
    labels <- names(x)
    if (is.null(labels)) labels <- as.character(seq_along(x))
    return(shiny::tagList(lapply(seq_along(x), function(i) {
      shiny::tags$details(open = TRUE, shiny::tags$summary(labels[[i]]),
                         .studio_value_ui(x[[i]], uncertain_zero))
    })))
  }
  if (!is.null(names(x))) return(.studio_table_ui(data.frame(
    name = names(x), value = vapply(seq_along(x), function(i) .studio_cell(x[[i]], uncertain_zero), ""),
    stringsAsFactors = FALSE)))
  shiny::tags$pre(.studio_cell(x, uncertain_zero))
}

.studio_result_ui <- function(result) {
  if (is.null(result)) return(.studio_blank())
  if (!is.null(result$error)) return(shiny::tagList(
    shiny::div(class = "alert alert-danger", role = "alert",
      "Unavailable / refused: ", result$error),
    .studio_code_ui(result$code)))
  x <- result$value
  wrapped <- inherits(x, c("dsomop_result", "dsomop_listing"))
  body <- if (wrapped) {
    ps <- x$per_site
    sites <- unique(c(result$sites, x$meta$servers, names(ps)))
    shiny::tagList(
      shiny::div(class = "studio-sites",
        lapply(sites, function(site) shiny::tags$section(class = "studio-site",
          shiny::h5(site), .studio_value_ui(ps[[site]]))),
        shiny::tags$section(class = "studio-site pooled", shiny::h5("Pooled"),
          if (is.null(x$pooled)) shiny::p(class = "studio-missing",
            x$meta$pooling_reason %||% "No pooled result was released.") else
            .studio_value_ui(x$pooled))),
      shiny::tags$details(shiny::tags$summary("Protection, pooling and reader metadata"),
                         .studio_value_ui(x$meta)))
  } else .studio_value_ui(x)
  shiny::tagList(
    lapply(result$warnings, function(w) shiny::div(class = "alert alert-warning", w)),
    if (wrapped && length(x$meta$warnings)) lapply(x$meta$warnings, function(w)
      shiny::div(class = "alert alert-warning", w)),
    body, .studio_code_ui(result$code))
}

.studio_code_ui <- function(code) {
  if (is.null(code)) return(NULL)
  shiny::tags$details(shiny::tags$summary("R call"),
                     shiny::tags$pre(class = "studio-code", code))
}

# Union metadata only for selectors. Never use this helper to pool measures.
.studio_choices <- function(result, column) {
  if (is.null(result) || !is.null(result$error)) return(character())
  x <- result$value
  frames <- if (inherits(x, c("dsomop_result", "dsomop_listing"))) x$per_site else list(x)
  values <- unique(unlist(lapply(frames, function(frame) {
    if (is.data.frame(frame) && column %in% names(frame)) as.character(frame[[column]])
  }), use.names = FALSE))
  values[!is.na(values) & nzchar(values)]
}

.studio_text <- function(x) {
  if (is.null(x) || !nzchar(trimws(x))) NULL else trimws(x)
}

.studio_csv <- function(x) {
  x <- .studio_text(x)
  if (is.null(x)) return(NULL)
  trimws(strsplit(x, ",", fixed = TRUE)[[1L]])
}

.studio_ids <- function(x, multiple = TRUE, optional = TRUE) {
  ids <- .studio_csv(x)
  if (is.null(ids) && optional) return(NULL)
  if (!length(ids) || any(!grepl("^[0-9]+$", ids)) ||
      any(as.numeric(ids) > .Machine$integer.max) || (!multiple && length(ids) != 1L)) {
    stop("Enter ", if (!multiple) "one concept ID" else "comma-separated concept IDs",
         " as non-negative integers.", call. = FALSE)
  }
  unique(as.integer(ids))
}

.studio_json <- function(text) {
  if (!isTRUE(jsonlite::validate(text))) stop("Enter a JSON object, not a local path or URL.", call. = FALSE)
  x <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  if (!is.list(x) || (length(x) && (is.null(names(x)) || any(!nzchar(names(x)))))) {
    stop("Enter a JSON object with named fields.", call. = FALSE)
  }
  x
}
