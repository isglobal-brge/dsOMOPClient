# Declarative analyst registry. Pooling names refer to .pooling_methods, and
# dedicated bounded statistics come directly from the validator's registry.
.omop_route_registry <- function() {
  groups <- list(
    counts = c("table_stats", "domain_coverage", "missingness", "value_counts",
               "concept_prevalence", "date_counts", "concept_locate", "achilles_results"),
    distributions = c("column_stats", "histogram", "concept_drilldown", "achilles_distribution"),
    crosstabs = "crosstab",
    metadata = c("metadata_union", "metadata_consensus", "common_tables", "common_columns",
                 "federation_contract", "table_union"),
    ohdsi = c("contract_tabular", "contract_effect_estimate", "contract_kaplan_meier")
  )
  apis <- c(
    table_stats = "ds.omop.table.stats", domain_coverage = "ds.omop.domain.coverage",
    missingness = "ds.omop.missingness", value_counts = "ds.omop.value.counts",
    concept_prevalence = "ds.omop.concept.prevalence", date_counts = "ds.omop.date.counts",
    concept_locate = "ds.omop.concept.locate", achilles_results = "ds.omop.achilles.results",
    column_stats = "ds.omop.column.stats", histogram = "ds.omop.value.histogram",
    concept_drilldown = "ds.omop.concept.drilldown",
    achilles_distribution = "ds.omop.achilles.distribution", crosstab = "ds.omop.crosstab",
    metadata_union = "ds.omop.concept.search", metadata_consensus = "ds.omop.analysis.get",
    common_tables = "ds.omop.tables", common_columns = "ds.omop.columns",
    federation_contract = "ds.omop.disclosure.settings", table_union = "ds.omop.ohdsi.tables"
  )
  rows <- lapply(names(.pooling_methods), function(id) {
    question <- names(groups)[vapply(groups, function(x) id %in% x, logical(1))]
    if (length(question) != 1L) {
      return(.omop_route_row(id, "unknown", "", "refusal", "Unregistered guidance",
        "No guidance is registered for this pooling route; do not infer its protection."))
    }
    route <- switch(question, metadata = "metadata", ohdsi = "catalogue_contract",
                    "small_cell_suppression")
    why <- switch(question,
      counts = "The release checks distinct-person support, withholds a whole table containing a small cell and otherwise releases exact counts.",
      distributions = paste0("The summary checks support and distribution rules; small groups and unsafe ",
        "statistics are unavailable. A pooling rule does not remove a release check."),
      crosstabs = paste0("A nonzero small cell withholds the whole table and its margins. ",
        "A cell missing or suppressed at any site stays unavailable in the pool."),
      metadata = "Only public or already admitted metadata is combined; pooling grants no access to private rows.",
      ohdsi = paste0("The server's immutable catalogue decides admission. Supply analysis = ",
        "an entry id for its conditional routes; pooling uses only results that each centre released."))
    api <- if (id %in% names(apis)) apis[[id]] else if (question == "ohdsi") {
      "ds.omop.analysis.run"
    } else ""
    .omop_route_row(id, question, api, route, "When permitted by the server's current policy", why,
                    pooling = .pooling_methods[[id]][["method"]])
  })
  private <- list(
    models = c("recipe_execute; dsBaseClient::ds.glm",
      "Assign the analytic table privately, then use an approved modelling method. dsOMOP's final table gate is followed by that method's own disclosure checks; model coefficients keep that method's controls."),
    survival = c("recipe_execute; ds.omop.analysis.run",
      "Survival and counting-process rows stay server-side after the final distinct-person gate. Catalogue survival summaries use their registered contract; downstream model methods own their release checks."),
    longitudinal = c("omop_repeated; recipe_execute; ds.omop.table.summary",
      "Repeated rows and person-period panels remain private. The final gate counts persons, not visits; later summaries use their own checks. Bounded releases reduce or cap each person's repeated contributions."),
    derived = c("omop_number_derive; recipe_execute; ds.omop.analysis.run",
      "Formulas, scores and derived variables are computed privately. Only final assigned components are gated; aggregate derivation entries use their catalogue contract.")
  )
  for (question in names(private)) {
    x <- private[[question]]
    rows[[length(rows) + 1L]] <- .omop_route_row(paste0("private_", question),
      question, x[[1L]], "release_gate", "Final private table publication", x[[2L]])
  }
  for (statistic in .SUMMARY_STATISTICS) {
    rows[[length(rows) + 1L]] <- .omop_route_row(paste0("summary_", statistic),
      "distributions", paste0("ds.omop.table.summary + omop_summary(\"", statistic, "\")"),
      "small_cell_suppression", "Private OMOP table",
      "Distinct-person support, small-cell suppression and distribution floors apply.")
  }
  rows[[length(rows) + 1L]] <- .omop_route_row("blocked_values", "derived",
    "recipe_execute", "refusal", "Direct identifiers, protected keys or disallowed free text",
    "Renaming or deriving from a blocked field does not bypass its privacy classification.")
  do.call(rbind, rows)
}

.omop_route_row <- function(id, question, api, route, when, why, pooling = "",
                            server = "local") {
  data.frame(id = id, question = question, api = api, route = route, when = when,
             why = why, pooling = unname(pooling), server = server, stringsAsFactors = FALSE)
}

.omop_route_labels <- c(
  release_gate = "final release gate", small_cell_suppression = "small-cell suppression",
  catalogue_contract = "server catalogue contract", metadata = "admitted metadata",
  refusal = "refusal")

.omop_route_analysis <- function(meta, scoped, site) {
  id <- meta$name %||% "analysis"
  d <- meta$route_guidance
  if (!is.list(d) || !identical(as.integer(d$version), 2L))
    return(.omop_route_row(id, "ohdsi", "ds.omop.analysis.run", "refusal",
      "Matching server required", "Use dsOMOP 2.11.0 or later.", server = site))
  if (isTRUE(d$requires_cohort) && !scoped)
    return(.omop_route_row(id, "ohdsi", "ds.omop.analysis.run", "refusal",
      "Scope required", "Supply a cohort or private table population.", server = site))
  .omop_route_row(id, "ohdsi", "ds.omop.analysis.run",
    if (identical(d$entry_mode, "assign")) "release_gate" else "small_cell_suppression",
    "Server nfilter settings", d$disclosure$rationale %||% "The catalogue checks distinct-person support and suppresses small cells.", server = site)
}

#' Find the disclosure controls for an analysis question
#'
#' Gives a short guide from this client's route and pooling registries. With an
#' \code{analysis} id, reads the existing server catalogue metadata and derives
#' conditional routes from each server's registered release contract and mode.
#' No analysis or patient data are read. Runtime availability is not tested.
#'
#' @param question A question family: \code{"counts"}, \code{"distributions"},
#'   \code{"crosstabs"}, \code{"models"}, \code{"survival"},
#'   \code{"longitudinal"}, \code{"ohdsi"}, \code{"derived"}, or
#'   \code{"metadata"}. \code{NULL} lists all families; \code{analysis} selects
#'   the OHDSI/catalogue family automatically.
#' @param analysis Optional catalogue id or unambiguous shorthand accepted by
#'   \code{\link{ds.omop.analysis.get}}. Omitting it keeps the guide offline.
#' @param scoped Whether the proposed catalogue request supplies a cohort or
#'   workspace-table scope. This describes the request; it sends no scope data.
#' @param symbol OMOP session symbol.
#' @param datasources DataSHIELD connections, used only with \code{analysis}.
#' @return An \code{omop_routes} data frame with registry id, question family,
#'   API, route, condition (\code{when}), reason (\code{why}), pooling method
#'   and server. Printing is short by default; \code{print(x, detail = "full")}
#'   shows every row. Unknown server route declarations produce refusal of
#'   guidance, never an inferred privacy claim.
#' @details This is prospective guidance. Execution applies the server's
#'   nfilter settings. An assigned table still requires a reviewed aggregate
#'   or model method before results can leave the server.
#' @examples
#' ds.omop.routes("counts")
#' print(ds.omop.routes("models"), detail = "full")
#' \dontrun{
#' ds.omop.routes(analysis = "achilles.3", datasources = conns)
#' ds.omop.routes(analysis = "cm.effect_estimate", scoped = TRUE,
#'                datasources = conns)
#' }
#' @seealso \code{\link{dsomop_route_guide}}, \code{\link{recipe_explain}},
#'   \code{\link{ds.omop.analysis.get}}, \code{\link{ds.omop.disclosure.settings}}
#' @export
ds.omop.routes <- function(question = NULL, analysis = NULL, scoped = FALSE,
                           symbol = "omop", datasources = NULL) {
  families <- c("counts", "distributions", "crosstabs", "models", "survival",
                "longitudinal", "ohdsi", "derived", "metadata")
  if (!is.null(question)) question <- match.arg(question, families)
  if (!is.logical(scoped) || length(scoped) != 1L || is.na(scoped)) {
    stop("scoped must be TRUE or FALSE.", call. = FALSE)
  }
  if (is.null(analysis)) {
    out <- .omop_route_registry()
    if (!is.null(question)) out <- out[out$question == question, , drop = FALSE]
    source <- "client registries (offline)"
  } else {
    if (!is.character(analysis) || length(analysis) != 1L || is.na(analysis) || !nzchar(analysis)) {
      stop("analysis must be one catalogue id.", call. = FALSE)
    }
    if (!is.null(question) && question != "ohdsi") {
      stop("Use question = 'ohdsi' or omit question when supplying analysis.", call. = FALSE)
    }
    session <- .get_session(symbol)
    datasources <- .resolve_datasources(datasources, symbol, session)
    meta <- .ds_safe_aggregate(datasources,
      expr = call("omopAnalysisGetDS", session$res_symbol, analysis, route_guidance = TRUE))
    missing <- setdiff(unique(c(names(datasources), names(attr(meta, "ds_errors")))), names(meta))
    for (site in missing) meta[site] <- list(NULL)
    if (!length(meta)) stop("No server catalogue metadata is available.", call. = FALSE)
    out <- do.call(rbind, lapply(names(meta), function(site) {
      .omop_route_analysis(meta[[site]], scoped, site)
    }))
    source <- "server catalogue declarations (runtime availability unchecked)"
  }
  rownames(out) <- NULL
  structure(out, class = c("omop_routes", "data.frame"), route_source = source)
}

#' @rdname ds.omop.routes
#' @param x An \code{omop_routes} result.
#' @param detail \code{"short"} (default) or \code{"full"}.
#' @param ... Additional printing arguments.
#' @export
print.omop_routes <- function(x, detail = c("short", "full"), ...) {
  detail <- match.arg(detail)
  cat("Analysis routes \u2014 ", attr(x, "route_source"), "\n", sep = "")
  if (detail == "full") {
    print.data.frame(x, row.names = FALSE, ...)
  } else {
    group <- if (all(x$server == "local")) x$question else x$server
    groups <- split(seq_len(nrow(x)), factor(group, levels = unique(group)))
    for (name in names(groups)) {
      rows <- groups[[name]]
      labels <- unname(.omop_route_labels[unique(x$route[rows])])
      labels[is.na(labels)] <- "unknown route"
      cat("  ", name, ": ", paste(labels, collapse = "; "), ".\n", sep = "")
    }
    cat("Use print(x, detail = \"full\") for APIs, conditions and reasons.\n")
  }
  cat("Execution applies the current checks; this guide does not approve a release.\n")
  invisible(x)
}

#' Choose an analysis route
#'
#' Start with \code{ds.omop.routes()} or select a question family. The returned
#' table names the API, the disclosure controls, their condition and its reason.
#' Printing the table with \code{detail = "full"} expands the short guide.
#'
#' Counts, distributions and crosstabs use their registered aggregate readers;
#' readers apply the dsBase support and small-cell rules. Typed summaries
#' expose the reviewed statistics of private tables. Models,
#' longitudinal panels, survival rows and derived variables start with private
#' server tables and a final distinct-person release gate. The downstream
#' modelling package applies its own disclosure rules.
#'
#' For a catalogue or OHDSI analysis, pass its id in \code{analysis}. Each
#' server's current declaration determines the guide. \code{scoped = TRUE}
#' describes a proposed cohort/table scope without sending any cohort data.
#' Unsupported metadata is reported as unavailable guidance. The actual
#' release's disclosure rule and execution checks always take precedence.
#'
#' @name dsomop_route_guide
#' @seealso \code{\link{ds.omop.routes}}, \code{\link{ds.omop.analysis.list}},
#'   \code{\link{recipe_explain}}, \code{\link{omop_summary}}
NULL
