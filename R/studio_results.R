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

.studio_read <- function(state, name, args = list(), dsbase = NULL) {
  fn <- .studio_public(name)
  supported <- names(formals(fn))
  if ("symbol" %in% supported) args$symbol <- state$symbol
  if ("datasources" %in% supported) args["datasources"] <- list(.studio_sources(state))
  if (name %in% c("ds.omop.status", "ds.omop.table"))
    dsbase <- dsbase %||% .studio_dsbase_status(.studio_sources(state), state$symbol)
  metadata <- name %in% c("ds.omop.analysis.list", "ds.omop.analysis.get",
    "ds.omop.concept.search", "ds.omop.concept.lookup", "ds.omop.concept.ancestors",
    "ds.omop.concept.descendants", "ds.omop.concept.synonyms", "ds.omop.concept.relationships",
    "ds.omop.tables", "ds.omop.columns", "ds.omop.achilles.catalog", "ds.omop.achilles.analyses")
  site_only <- name %in% c("ds.omop.ohdsi.status", "ds.omop.ohdsi.summary", "ds.omop.achilles.status",
    "recipe_validate", "recipe_preview", "ds.omop.plan.validate", "ds.omop.plan.preview")
  if ("type" %in% supported && is.null(args$type)) args$type <- if (metadata || site_only) "split" else "both"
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
  result <- .studio_capture({
    if (name == "ds.omop.table") .studio_require_dsbase(dsbase)
    do.call(fn, args)
  }, code, state$sites)
  result$dsbase <- dsbase
  result$metadata <- metadata
  if (name %in% c("ds.omop.ohdsi.summary", "ds.omop.ohdsi.status"))
    result$rows_empty <- "No result tables were reported for this tool."
  state$history <- c(state$history, list(list(time = as.character(Sys.time()),
    code = code, error = result$error, warnings = result$warnings)))
  result
}

.studio_card <- function(title, ...) {
  bslib::card(bslib::card_header(title), bslib::card_body(...))
}

.studio_blank <- function(text = "Load results to display this view.") {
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

.studio_table_ui <- function(x, uncertain_zero = FALSE,
    empty = "No released rows. Omitted or suppressed categories are not zero.", compact = TRUE) {
  if (!nrow(x)) return(.studio_blank(empty))
  key_columns <- if (all(c("name", "description") %in% names(x)))
    c("name", "description", "domain", "availability") else
    if (all(c("id", "summary") %in% names(x)))
      c("id", "title", "category", "summary", "required_parameters") else
      if (all(c("concept_id", "concept_name", "vocabulary_id") %in% names(x)))
        c("concept_id", "concept_name", "domain_id", "vocabulary_id", "standard_concept") else character()
  if (length(key_columns) && "suppressed" %in% names(x)) key_columns <- c(key_columns, "suppressed")
  if (compact && ncol(x) > 7L && length(key_columns)) return(shiny::tagList(
    .studio_table_ui(x[, intersect(key_columns, names(x)), drop = FALSE], uncertain_zero, empty, compact = FALSE),
    shiny::tags$details(shiny::tags$summary("All returned columns"),
      .studio_table_ui(x, uncertain_zero, empty, compact = FALSE))))
  long <- nrow(x) > 30L || (nrow(x) > 10L && any(c("summary", "description") %in% names(x)))
  kv <- identical(names(x), c("Field", "Value"))
  catalog <- identical(names(x), c("name", "description", "domain", "availability"))
  shiny::tagList(
    if (long) .studio_blank(paste(nrow(x), "rows. Scroll within the table to inspect all rows.")),
    shiny::div(class = paste("studio-scroll", if (long) "studio-scroll-long"), shiny::tags$table(
      class = paste("table table-sm table-hover studio-table", if (kv) "studio-kv", if (catalog) "studio-catalog"),
      shiny::tags$thead(shiny::tags$tr(lapply(names(x), shiny::tags$th))),
      shiny::tags$tbody(lapply(seq_len(nrow(x)), function(i) {
        suppressed <- "suppressed" %in% names(x) && isTRUE(x$suppressed[[i]])
        shiny::tags$tr(lapply(x, function(col) {
          value <- if (suppressed) "Suppressed" else .studio_cell(col[[i]], uncertain_zero)
          shiny::tags$td(class = if (grepl("Not released|Suppressed|possibly suppressed", value))
            "studio-missing", value)
        }))
      }))
    )))
}

.studio_factor_table_ui <- function(x) {
  # Publication can already have masked categories; the public reader cannot
  # distinguish suppressed zeros from unused levels. Preserve that ambiguity.
  body <- unclass(x)
  tables <- body$output.list
  body$output.list <- NULL
  counts <- grep("counts$", names(tables), value = TRUE)
  combined <- grep("COMBINED.*counts$", counts, value = TRUE)
  primary <- if (length(combined)) combined[[1L]] else if (length(counts)) counts[[1L]] else if (length(tables)) names(tables)[[1L]] else character()
  per_site <- tables[["TABLE_rvar.by.study_counts"]]
  single <- !is.null(per_site) && length(dim(per_site)) == 2L && ncol(per_site) == 1L
  labels <- c(TABLE_rvar.by.study_counts = "Counts by site",
    TABLE_rvar.by.study_row.props = "Share of each category by site",
    TABLE_rvar.by.study_col.props = "Category proportions within each site",
    TABLES.COMBINED_all.sources_counts = if (single) "Counts" else "Pooled counts",
    TABLES.COMBINED_all.sources_proportions = if (single) "Proportions" else "Pooled proportions")
  extra <- setdiff(names(tables), primary)
  # Remove only verified redundant single-site tables from the main display.
  # The untouched original reply remains available under Reader details.
  if (single && primary %in% combined && .studio_equal(as.vector(per_site), as.vector(tables[[primary]])))
    extra <- setdiff(extra, c("TABLE_rvar.by.study_counts", "TABLE_rvar.by.study_row.props"))
  if (single && .studio_equal(as.vector(tables[["TABLE_rvar.by.study_col.props"]]),
      as.vector(tables[["TABLES.COMBINED_all.sources_proportions"]])))
    extra <- setdiff(extra, "TABLE_rvar.by.study_col.props")
  title <- function(name) if (name %in% names(labels)) labels[[name]] else gsub("_", " ", name, fixed = TRUE)
  shiny::tagList(
    .studio_blank(paste("Published factor counts and proportions come directly from the public table reader.",
      "A zero may represent an unused level or a previously suppressed category.",
      "Studio labels these cells 'Zero / possibly suppressed' because the reader cannot distinguish them.")),
    if (identical(attr(x, "small"), "missing")) .studio_blank(
      "This reader also made small categories or cells missing before tabulation, with secondary suppression."),
    if (length(body$validity.message)) .studio_blank(.studio_cell(body$validity.message)),
    if (length(primary)) shiny::tagList(shiny::h5(title(primary)),
      .studio_value_ui(tables[[primary]], uncertain_zero = TRUE)),
    lapply(extra, function(name) shiny::tags$details(shiny::tags$summary(title(name)),
      .studio_value_ui(tables[[name]], uncertain_zero = grepl("counts|props|proportions", name)))),
    shiny::tags$details(shiny::tags$summary("Reader details"),
      .studio_value_ui(body), lapply(names(tables), function(name)
        shiny::tags$details(shiny::tags$summary(name), .studio_value_ui(tables[[name]],
          uncertain_zero = grepl("counts|props|proportions", name))))))
}

.studio_value_ui <- function(x, uncertain_zero = FALSE,
    empty = "No released rows. Omitted or suppressed categories are not zero.") {
  if (is.null(x)) return(shiny::p(class = "studio-missing", "Not released / unavailable"))
  if (inherits(x, c("dsomop_result", "dsomop_listing"))) return(.studio_result_ui(list(value = x)))
  if (inherits(x, "dsomop_table")) return(.studio_factor_table_ui(x))
  if (is.data.frame(x)) return(.studio_table_ui(x, uncertain_zero, empty))
  if (is.array(x)) {
    if (length(dim(x)) == 1L) {
      frame <- data.frame(level = dimnames(x)[[1L]] %||% seq_along(x), value = as.vector(x))
    } else if (length(dim(x)) == 2L) {
      frame <- as.data.frame.matrix(x)
      frame <- cbind(level = rownames(frame), frame, stringsAsFactors = FALSE)
    } else frame <- as.data.frame.table(x, responseName = "value", stringsAsFactors = FALSE)
    return(.studio_table_ui(frame, uncertain_zero, empty))
  }
  if (is.list(x) && is.matrix(x$counts) && !is.null(x$row_col) && !is.null(x$col_col)) {
    details <- x; details$counts <- NULL
    missing_labels <- unique(c(
      if (grepl("(^|_)concept_id$", x$row_col)) rownames(x$counts)[grepl("^[0-9]+$", rownames(x$counts))],
      if (grepl("(^|_)concept_id$", x$col_col)) colnames(x$counts)[grepl("^[0-9]+$", colnames(x$counts))]))
    return(shiny::tagList(
      .studio_blank(paste("Rows:", x$row_col, "\u00b7 Columns:", x$col_col, "\u00b7 Count:", x$count_mode)),
      .studio_value_ui(x$counts, uncertain_zero, empty),
      if (length(missing_labels)) .studio_blank(paste("Vocabulary labels were not returned for concept IDs",
        paste(missing_labels, collapse = ", "), "\u2014 the IDs are shown.")),
      shiny::tags$details(shiny::tags$summary("Cross-tab details"), .studio_value_ui(details, uncertain_zero, empty))))
  }
  if (is.list(x)) {
    if (!length(x)) return(.studio_blank("None."))
    labels <- names(x)
    if (is.null(labels)) labels <- as.character(seq_along(x))
    scalar <- vapply(x, function(v) is.null(v) || (is.atomic(v) && is.null(dim(v))), logical(1))
    long <- vapply(x, function(v) is.character(v) &&
      (sum(nchar(v), na.rm = TRUE) > 320L || sum(lengths(strsplit(v, "\n", fixed = TRUE))) > 4L), logical(1))
    scalar <- scalar & !long
    tabular <- vapply(x, function(v) is.data.frame(v) || is.array(v), logical(1))
    shiny::tagList(
      if (any(scalar)) .studio_table_ui(data.frame(
        Field = gsub("_", " ", labels[scalar], fixed = TRUE),
        Value = vapply(x[scalar], .studio_cell, "", uncertain_zero = uncertain_zero),
        stringsAsFactors = FALSE)),
      lapply(which(tabular), function(i) shiny::tagList(
        shiny::h6(gsub("_", " ", labels[[i]], fixed = TRUE)),
        .studio_value_ui(x[[i]], uncertain_zero, empty))),
      lapply(which(!scalar & !tabular), function(i) shiny::tags$details(
        shiny::tags$summary(gsub("_", " ", labels[[i]], fixed = TRUE)),
        .studio_value_ui(x[[i]], uncertain_zero, empty))))
  } else if (!is.null(names(x))) .studio_table_ui(data.frame(
    name = names(x), value = vapply(seq_along(x), function(i) .studio_cell(x[[i]], uncertain_zero), ""),
    stringsAsFactors = FALSE)) else shiny::p(.studio_cell(x, uncertain_zero))
}

.studio_equal <- function(a, b) isTRUE(all.equal(a, b, check.attributes = FALSE))

# Compare public metadata only. This never combines measures or fills omissions.
.studio_metadata_ui <- function(ps, empty) {
  if (!length(ps)) return(.studio_blank(empty))
  first <- ps[[1L]]
  if (all(vapply(ps, .studio_equal, logical(1), b = first))) return(shiny::tagList(
    .studio_blank(paste("Shared by", paste(names(ps), collapse = ", "))),
    .studio_value_ui(first, empty = empty)))
  common <- NULL
  different <- ps
  if (all(vapply(ps, is.data.frame, logical(1))) &&
      all(vapply(ps, function(v) identical(names(v), names(first)), logical(1)))) {
    keys <- lapply(ps, function(frame) vapply(seq_len(nrow(frame)), function(i)
      jsonlite::toJSON(frame[i, , drop = FALSE], dataframe = "rows", na = "null"), ""))
    shared <- Reduce(intersect, keys)
    common <- first[match(shared, keys[[1L]]), , drop = FALSE]
    different <- Map(function(frame, key) frame[!key %in% shared, , drop = FALSE], ps, keys)
  } else if (all(vapply(ps, function(v) is.list(v) && !is.data.frame(v), logical(1)))) {
    shared <- Reduce(intersect, lapply(ps, names))
    shared <- shared[vapply(shared, function(key)
      all(vapply(ps, function(v) .studio_equal(v[[key]], first[[key]]), logical(1))), logical(1))]
    common <- first[shared]
    different <- lapply(ps, function(v) v[setdiff(names(v), shared)])
  }
  shiny::tagList(
    if (length(common) && (!is.data.frame(common) || nrow(common))) shiny::tagList(
      shiny::h5("Shared metadata"), .studio_value_ui(common, empty = empty)),
    .studio_blank("Metadata differs between sites. Expand a site to inspect its differences."),
    lapply(names(different), function(site) shiny::tags$details(class = "studio-site",
      shiny::tags$summary(site), .studio_value_ui(different[[site]], empty = "No differences."))))
}

.studio_result_ui <- function(result, empty = "Load results to display this view.", metadata = NULL) {
  if (is.null(result)) return(.studio_blank(empty))
  if (!is.null(result$error)) return(shiny::tagList(
    shiny::div(class = "alert alert-danger", role = "alert",
      "Unavailable / refused: ", result$error),
    .studio_code_ui(result$code)))
  x <- result$value
  wrapped <- inherits(x, c("dsomop_result", "dsomop_listing"))
  public_metadata <- isTRUE(metadata %||% result$metadata)
  value_ui <- function(value) .studio_value_ui(value, empty = result$rows_empty %||%
    "No released rows. Omitted or suppressed categories are not zero.")
  body <- if (wrapped) {
    ps <- x$per_site
    sites <- unique(c(result$sites, x$meta$servers, names(ps)))
    ps <- stats::setNames(lapply(sites, function(site) ps[[site]]), sites)
    single <- length(sites) == 1L
    shiny::tagList(
      if (public_metadata) .studio_metadata_ui(ps, "No matching entries.") else shiny::tagList(
        if (!single && !is.null(x$pooled)) shiny::tags$section(class = "studio-site pooled",
          shiny::h5("Pooled"), value_ui(x$pooled)),
        if (single) shiny::tags$section(class = "studio-site", shiny::h5(sites[[1L]]),
          value_ui(ps[[1L]])),
        if (single && !is.null(x$pooled) && !.studio_equal(ps[[1L]], x$pooled))
          shiny::tags$details(class = "studio-site pooled", shiny::tags$summary("Pooled"), value_ui(x$pooled)),
        if (!single) shiny::tagList(
          shiny::h5("Per-site results"),
          lapply(sites, function(site) shiny::tags$details(class = "studio-site",
            shiny::tags$summary(site), value_ui(ps[[site]]))),
          if (is.null(x$pooled) && length(x$meta$pooling_reason)) .studio_blank(x$meta$pooling_reason))),
      shiny::tags$details(shiny::tags$summary("Protection, pooling and reader metadata"),
                         .studio_value_ui(x$meta)))
  } else value_ui(x)
  shiny::tagList(
    lapply(result$warnings, function(w) shiny::div(class = "alert alert-warning", w)),
    if (wrapped && length(x$meta$warnings)) lapply(x$meta$warnings, function(w)
      shiny::div(class = "alert alert-warning", w)),
    body, .studio_code_ui(result$code))
}

# Lead with a summary while keeping public warnings visible and all details available.
.studio_summary_ui <- function(result, summary, details) {
  x <- result$value
  warnings <- result$warnings
  if (inherits(x, c("dsomop_result", "dsomop_listing"))) warnings <- c(warnings, x$meta$warnings)
  shiny::tagList(lapply(unique(warnings), function(w) shiny::div(class = "alert alert-warning", w)),
    summary, shiny::tags$details(shiny::tags$summary(details), .studio_result_ui(result)))
}

# A concise view of public connection information, including site failures.
.studio_status_ui <- function(result, empty = "Load the overview to inspect connected sites.") {
  if (is.null(result) || !is.null(result$error)) return(.studio_result_ui(result, empty))
  x <- result$value
  sites <- result$sites %||% names(x$capabilities)
  rows <- lapply(sites, function(site) {
    cap <- x$capabilities[[site]]
    ping <- x$ping[[site]]
    data.frame(Site = site, Status = if (isTRUE(ping$alive)) "Connected" else
      .studio_cell(ping$error %||% "Unavailable"), DBMS = .studio_cell(cap$dbms),
      CDM = .studio_cell(cap$cdm_info$cdm_version), People = .studio_cell(cap$total_persons),
      dsBase = .studio_dsbase_label(result$dsbase[[site]]),
      check.names = FALSE)
  })
  shiny::tagList(if (length(rows)) .studio_table_ui(do.call(rbind, rows)),
    .studio_blank("People are protected counts returned by the connection reader."),
    shiny::tags$details(shiny::tags$summary("Full connection details"), .studio_result_ui(result)))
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
