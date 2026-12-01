# Pure declaration projection: these helpers never inspect released cells,
# selected dates, frequencies or server state, and never resolve a vocabulary.
.codebookVersions <- function(session, sites) {
  lapply(stats::setNames(sites, sites), function(site) {
    cap <- session$capabilities[[site]]
    scalar <- function(x) if (length(x) == 1L && !is.na(x)) as.character(x) else "unresolved"
    list(cdm_version = scalar(cap$cdm_info$cdm_version),
      cdm_spec_version = scalar(cap$spec_version),
      server_version = scalar(session$server_versions[[site]]))
  })
}

.codebookConceptField <- function(table, column) {
  concept <- grepl("(^|_)concept_id$", column)
  role <- if (concept) "concept" else "value"
  for (version in c("5.4", "5.3")) {
    cache_key <- paste0("roles_", version)
    rows <- .cdm_tables_cache[[cache_key]]
    if (is.null(rows)) {
      path <- system.file("ohdsi", paste0("roles-", version, ".csv"), package = "dsOMOPClient")
      rows <- utils::read.csv(path, colClasses = "character", na.strings = character())
      .cdm_tables_cache[[cache_key]] <- rows
    }
    row <- rows[rows$table_name == table, , drop = FALSE]
    if (nrow(row) != 1L) next
    map <- c(domain_concept_col = "domain", alt_domain_concept_col = "domain",
      type_concept_col = "type", value_concept_col = "value", unit_col = "unit",
      operator_col = "operator", qualifier_col = "qualifier")
    for (field in names(map)) if (identical(row[[field]], column)) role <- map[[field]]
    extra <- strsplit(row$role_concept_cols, ";", fixed = TRUE)[[1L]]
    for (item in extra) {
      pair <- strsplit(item, ":", fixed = TRUE)[[1L]]
      if (length(pair) == 2L && pair[[2L]] == column) role <- pair[[1L]]
    }
  }
  list(table = table, column = column, role = role,
    namespace = if (!concept) "not_applicable" else if (.sourceConceptColumn(column, table)) "source" else "vocabulary",
    standard = if (!concept) "not_applicable" else if (.sourceConceptColumn(column, table)) "source" else "standard_role",
    vocabulary_id = if (concept) "unresolved" else "not_applicable")
}

.codebookInterop <- function(row, plan, output, component, formulas, versions) {
  node <- plan$outputs[[output]]
  variable <- row$derivation$variable
  if (is.null(variable)) variable <- node$number_columns[[row$stable_key]] %||%
    node$category_columns[[row$stable_key]] %||% plan$variables[[row$stable_key]]
  sources <- windows <- methods <- list()
  add <- function(kind, id, declaration, version = plan$meta$semantic_version %||% "unresolved",
                  version_basis = "recipe_semantic_version") {
    methods[[length(methods) + 1L]] <<- list(kind = kind, id = id, version = version,
      version_basis = version_basis, declaration = declaration)
  }
  source <- function(ref, value = NULL, seen = character()) {
    if (!is.list(ref)) return(invisible(NULL))
    event <- ref$event; interval <- ref$interval
    id <- event %||% interval
    if (is.null(id) || id %in% seen) return(invisible(NULL))
    if (!is.null(interval)) {
      declaration <- plan$intervals[[id]]
      add("interval", declaration$kind %||% "era", declaration)
      source(declaration$source, value, c(seen, id))
      return(invisible(NULL))
    }
    declaration <- plan$events[[id]]
    table <- declaration$table
    if (is.null(table)) {
      # Cost and episode-member adapters have no single physical value role.
      sources[[length(sources) + 1L]] <<- list(event = id, declaration = declaration, namespace = "unresolved")
      return(invisible(NULL))
    }
    column <- value %||% declaration$value$column %||% "value_as_number"
    if (column == "value") column <- declaration$value$column %||% "value_as_number"
    if (column == "concept_id") column <- declaration$concept_col %||% .role_domain_concept(table) %||% column
    sources[[length(sources) + 1L]] <<- list(event = id, value = .codebookConceptField(table, column),
      selection = .codebookConceptField(table, declaration$concept_col %||% .role_domain_concept(table) %||% "concept_id"),
      concept_set = declaration$concept_set)
  }
  scores <- c("charlson", "chads2", "chadsvasc", "dcsi", "hfrs", "elixhauser", "has_bled")
  walk <- function(x, path = "variable") {
    if (!is.list(x)) return(invisible(NULL))
    if (!is.null(x$source)) source(x$source, x$reducer$value %||% x$value)
    if (!is.null(x$raw)) sources[[length(sources) + 1L]] <<- list(value = .codebookConceptField(x$raw$table, x$raw$column))
    if (!is.null(x$window)) windows[[path]] <<- list(anchor = x$window$anchor %||% "index", declaration = x$window)
    if (!is.null(x$reducer)) {
      add("reducer", x$reducer$fn, x$reducer)
      if (is.null(x$reducer$window) && !is.null(x$source)) windows[[paste0(path, "/reducer")]] <<-
        list(anchor = "index", declaration = list(start = NULL, end = NULL), origin = "unbounded default")
    }
    if (!is.null(x$derived)) {
      d <- x$derived
      add(if (d$kind %in% scores) "score" else "derivation", d$kind, d)
      if (d$kind %in% scores) windows[[paste0(path, "/score")]] <<- list(
        anchor = if (is.null(d$reference_date)) "index" else "reference_date",
        declaration = list(start = NULL, end = 0L, reference_date = d$reference_date))
      if (d$kind == "repeated") windows[[paste0(path, "/repeated")]] <<- list(
        anchor = d$timepoints$anchor %||% "index", point = d$point,
        declaration = d$timepoints %||% d$visits)
      demographic <- switch(d$kind, race = "race_concept_id", ethnicity = "ethnicity_concept_id", sex_mf = "gender_concept_id", NULL)
      if (!is.null(demographic)) sources[[length(sources) + 1L]] <<- list(value = .codebookConceptField("person", demographic))
    }
    for (key in names(x)) if (is.list(x[[key]])) walk(x[[key]], paste0(path, "/", key))
    if (is.null(names(x))) for (i in seq_along(x)) walk(x[[i]], paste0(path, "/", i))
  }
  if (!is.null(variable)) walk(variable)
  else {
    add("output", node$format, list(format = node$format, options = node$options, component = component))
    for (ref in c(node$sources, node$options$sources)) source(ref,
      if (row$semantic_type == "concept") "concept_id" else NULL)
    walk(list(window = node$options$window), "output")
  }
  owners <- names(plan$variables)[vapply(names(plan$variables), function(key)
    row$stable_key %in% .pnv2VariableColumns(key, plan$variables[[key]]), logical(1))]
  for (path in names(formulas)) if (any(vapply(owners, function(owner)
      startsWith(paste0(path, "/"), paste0("/variables/", owner, "/")), logical(1)))) {
    f <- formulas[[path]]
    add("formula", f$id, f, f$version, "formula_definition")
  }
  # A concept namespace describes the value only when the producer preserves
  # concepts. Counts/flags/measures retain concept selection in inputs instead.
  namespaces <- unique(vapply(sources, function(x) x$value$namespace %||% "unresolved", ""))
  namespace <- if (!identical(row$semantic_type, "concept")) "not_applicable" else {
    namespaces <- setdiff(namespaces, "not_applicable")
    if (length(namespaces) == 1L) namespaces else if (length(namespaces)) "mixed" else "unresolved"
  }
  list(schema_version = "ohdsi-declaration-1", concept_namespace = namespace,
    role = row$semantic_type, inputs = sources,
    time_window = list(reference = "index unless the declaration names another anchor",
      status = if (length(windows)) "declared" else if (row$semantic_type == "key") "not_applicable" else "producer_default",
      windows = windows, interpretation = "Declared selection bounds; never observed dates or proof of coverage."),
    cdm_version = list(declared = plan$meta$cdm_version %||% "unresolved", per_site = versions),
    method = list(steps = methods, client_version = plan$meta$client_version %||% "unresolved",
      semantic_version = plan$meta$semantic_version %||% "unresolved"),
    provenance = "public plan and already admitted metadata; vocabulary and occurrence are not inferred")
}
