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
    ohdsi = c("contract_tabular", "contract_effect_estimate", "contract_kaplan_meier",
              "protected_components")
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
      counts = "The release checks distinct-person support, suppresses small cells and bands released counts.",
      distributions = paste0("The summary checks support and distribution rules; small groups and unsafe ",
        "statistics are unavailable. A pooling rule does not remove a release check."),
      crosstabs = paste0("Primary and complementary suppression protect cells; exact margins are withheld. ",
        "A cell missing or suppressed at any site stays unavailable in the pool."),
      metadata = "Only public or already admitted metadata is combined; pooling grants no access to private rows.",
      ohdsi = paste0("The server's current catalogue contract decides protection. Supply analysis = ",
        "an entry id for its conditional routes; the pooling strategy alone is not a privacy guarantee."))
    api <- if (id %in% names(apis)) apis[[id]] else if (question == "ohdsi") {
      "ds.omop.analysis.run"
    } else ""
    if (id %in% c("achilles_results", "achilles_distribution")) why <- paste0(why,
      " This standard community-tool reader is refused when the server selects DP-only mode.")
    .omop_route_row(id, question, api, route, "When permitted by the server's current policy", why,
                    pooling = .pooling_methods[[id]][["method"]])
  })
  private <- list(
    models = c("recipe_execute; dsBaseClient::ds.glm",
      "Assign the analytic table privately, then use an approved modelling method. dsOMOP's final table gate is followed by that method's own disclosure checks; model coefficients are not automatically DP."),
    survival = c("recipe_execute; ds.omop.analysis.run",
      "Survival and counting-process rows stay server-side after the final distinct-person gate. Catalogue survival summaries use their registered contract; downstream model methods own their release checks."),
    longitudinal = c("omop_repeated; recipe_execute; ds.omop.dp.release",
      "Repeated rows and person-period panels remain private. The final gate counts persons, not visits; later summaries use their own checks. Bounded releases reduce or cap each person's repeated contributions."),
    derived = c("omop_number_derive; recipe_execute; ds.omop.analysis.run",
      "Formulas, scores and derived variables are computed privately. Only final assigned components are gated; aggregate derivation entries use their catalogue contract.")
  )
  for (question in names(private)) {
    x <- private[[question]]
    rows[[length(rows) + 1L]] <- .omop_route_row(paste0("private_", question),
      question, x[[1L]], "release_gate", "Final private table publication", x[[2L]])
  }
  for (statistic in .DP_STATISTICS) {
    question <- if (statistic %in% c("count", "bounded_record_count", "bounded_distinct", "binary_rate")) {
      "counts"
    } else "distributions"
    rows[[length(rows) + 1L]] <- .omop_route_row(paste0("bounded_", statistic), question,
      paste0("ds.omop.dp.release + omop_privacy(\"", statistic, "\")"),
      "conditional_protection", "A supported bounded statistic on a private server table",
      paste0("The server chooses deterministic fixed-synopsis DP on its registered public basis, ",
        "or heuristic realised-sticky noise on realised contributions. DP-only mode refuses the ",
        "latter. Bounds, domains and per-person contribution limits must match the server contract."))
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
  deterministic_dp = "deterministic DP (bounded vector only)",
  deterministic_noise = "deterministic noise (heuristic)",
  mixed_protection = "standard checks plus protected fields",
  conditional_protection = "DP or heuristic noise, according to the contract",
  catalogue_contract = "server catalogue contract", metadata = "admitted metadata",
  refusal = "refusal")

.omop_route_analysis <- function(meta, scoped, site) {
  id <- if (is.list(meta) && is.character(meta$name) && length(meta$name) == 1L) meta$name else "analysis"
  add <- function(route, when, why) .omop_route_row(id, "ohdsi", "ds.omop.analysis.run",
    route, when, why, server = site)
  unknown <- function() add("refusal", "Route metadata unavailable or unsupported",
    "This server does not declare a recognised route contract. Guidance cannot establish protection; align package versions or inspect the method's own documentation.")
  d <- if (is.list(meta)) meta$route_guidance else NULL
  scalar_choice <- function(x, choices) is.character(x) && length(x) == 1L &&
    !is.na(x) && x %in% choices
  if (!is.list(d) || !is.numeric(d$version) || !identical(as.numeric(d$version), 1) ||
      !scalar_choice(d$mode, c("standard", "auto", "dp")) ||
      !scalar_choice(d$entry_mode, c("assign", "aggregate"))) return(unknown())
  scalar_flag <- function(x) is.logical(x) && length(x) == 1L && !is.na(x)
  flags <- c("accepts_cohort", "accepts_tables", "requires_cohort")
  if (!all(vapply(d[flags], scalar_flag, logical(1)))) return(unknown())
  if (scoped && !d$accepts_cohort && !d$accepts_tables) {
    return(add("refusal", "A scope was requested", "This catalogue entry accepts neither cohort nor workspace-table scoping."))
  }
  if (!scoped && d$requires_cohort) {
    return(add("refusal", "No scope was supplied", "This catalogue entry requires a cohort scope."))
  }
  if (d$entry_mode == "assign") {
    return(add("release_gate", "Final private assignment", "Rows stay server-side. The final assigned component must pass the distinct-person gate; later aggregates apply their own checks."))
  }
  c <- d$contract
  if (!is.null(c)) {
    flags <- c("has_mechanism", "fixed_basis", "mixed", "protected_always", "standard_compat")
    if (!is.list(c) || !all(vapply(c[flags], scalar_flag, logical(1))) ||
        !is.character(c$masked_always) || !is.character(c$masked_scoped)) return(unknown())
  }
  masked <- if (is.null(c)) character(0) else unique(c(c$masked_always, if (scoped) c$masked_scoped))
  standard <- paste0("The standard route checks support, suppresses small cells and bands counts.",
    if (length(masked)) paste0(" These contracted fields remain unavailable: ", paste(masked, collapse = ", "), "."))
  if (is.null(c) || !c$has_mechanism) {
    return(if (d$mode == "dp") add("refusal", "Current mode is DP-only",
      "This entry has no registered protected mechanism; DP-only mode refuses standard statistics.") else
        add("small_cell_suppression", paste0("Current mode is ", d$mode), standard))
  }
  if (d$mode == "standard" && !c$protected_always) {
    if (c$standard_compat) {
      return(rbind(add("mixed_protection", "Standard mode; service ready and protected block releasable",
        paste0("The registered compatibility route fills masked fields from heuristic realised-sticky ",
          "components; other fields retain standard controls. This is not formal DP. ",
          "The actual release identifies which fields were filled.")),
        add("small_cell_suppression", "Standard mode; service or protected block unavailable", standard)))
    }
    return(add("small_cell_suppression", "Current mode is standard", standard))
  }
  fixed <- !scoped && c$fixed_basis
  if (d$mode == "dp" && (!fixed || c$mixed)) {
    return(add("refusal", "Current mode is DP-only",
      "DP-only mode accepts only unscoped fixed-synopsis protection. This request would use realised-contribution noise or include standard statistics."))
  }
  why <- if (fixed) paste0(
    "A registered public basis uses one deterministically noised bounded vector. Its mechanism ",
    "guarantee excludes exact admission gates and the whole API transcript. A failed membership-generation read refuses the request.") else paste0(
    "The scoped or non-fixed population uses deterministic realised-contribution noise. This is ",
    "heuristic protection with no formal mechanism epsilon or delta, and no whole-transcript DP guarantee.")
  if (c$mixed) why <- paste0(why, " Standard fields keep their disclosure checks; only contracted fields use protected components.")
  protected <- add(if (c$mixed) "mixed_protection" else if (fixed) "deterministic_dp" else "deterministic_noise",
                   paste0("Current mode is ", d$mode, "; protection service ready"), why)
  fallback <- if (d$mode == "dp" || c$protected_always) {
    add("refusal", "Protection service unavailable",
        "This request has no standard fallback; it is refused or returns a stable unavailable status.")
  } else add("small_cell_suppression", "Protection service unavailable", standard)
  rbind(protected, fallback)
}

#' Find the protection route for an analysis question
#'
#' Gives a short guide from this client's route and pooling registries. With an
#' \code{analysis} id, reads the existing server catalogue metadata and derives
#' conditional routes from each server's registered release contract and mode.
#' No analysis is run and no support, patient values, noise keys or private
#' membership generations are requested. Runtime availability is not tested.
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
#' @details This is prospective guidance. Execution and the protection label
#'   on the actual release remain authoritative. Fixed-synopsis DP concerns its
#'   bounded vector only; exact support gates and the complete API transcript
#'   are outside that guarantee. Realised-sticky noise is heuristic and is
#'   never labelled formal DP. Assigning a table does not guarantee that a
#'   subsequent model or aggregate will be releasable.
#' @examples
#' ds.omop.routes("counts")
#' print(ds.omop.routes("models"), detail = "full")
#' \dontrun{
#' ds.omop.routes(analysis = "achilles.3", datasources = conns)
#' ds.omop.routes(analysis = "cm.effect_estimate", scoped = TRUE,
#'                datasources = conns)
#' }
#' @seealso \code{\link{dsomop_route_guide}}, \code{\link{recipe_explain}},
#'   \code{\link{ds.omop.analysis.get}}, \code{\link{ds.omop.dp.status}}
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
  cat("Analysis routes — ", attr(x, "route_source"), "\n", sep = "")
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
#' table names the API, the protection route, its condition and its reason.
#' Printing the table with \code{detail = "full"} expands the short guide.
#'
#' Counts, distributions and crosstabs use their registered aggregate readers;
#' ordinary readers apply support checks, suppression and count banding.
#' Bounded statistics also have a dedicated protected route. Models,
#' longitudinal panels, survival rows and derived variables start with private
#' server tables and a final distinct-person release gate. The downstream
#' modelling package applies its own disclosure rules.
#'
#' For a catalogue or OHDSI analysis, pass its id in \code{analysis}. Each
#' server's current declaration determines the guide. \code{scoped = TRUE}
#' describes a proposed cohort/table scope without sending any cohort data.
#' Fixed-synopsis DP and heuristic realised-sticky noise are separate routes;
#' DP-only mode refuses requests requiring the latter or standard statistics.
#' Unsupported metadata is reported as unavailable guidance. The actual
#' release's protection label and execution checks always take precedence.
#'
#' @name dsomop_route_guide
#' @seealso \code{\link{ds.omop.routes}}, \code{\link{ds.omop.analysis.list}},
#'   \code{\link{recipe_explain}}, \code{\link{omop_privacy}}
NULL
