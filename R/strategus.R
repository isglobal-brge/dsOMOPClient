# Closed, client-only Strategus adapter. Serialized module/class/function names
# remain data; neither Strategus nor a module package is loaded or invoked.
.strategus_records <- function(x, path) {
  if (is.null(x)) return(list())
  if (!is.list(x) || is.object(x)) stop(path, " must be an array of records.", call. = FALSE)
  if (is.null(names(x))) {
    if (!all(vapply(x, is.list, logical(1)))) stop(path, " must contain objects.", call. = FALSE)
    return(x)
  }
  # ParallelLogger serializes a data.frame as a column-oriented JSON object.
  columns <- x[!grepl("^attr_", names(x))]
  sizes <- lengths(columns)
  if (!length(columns) || length(unique(sizes)) != 1L)
    stop(path, " must have equally sized columns.", call. = FALSE)
  lapply(seq_len(sizes[[1L]]), function(i) lapply(columns, function(column) column[[i]]))
}

.strategus_scalar <- function(x, type = "character") {
  !is.object(x) && length(x) == 1L && !is.na(x) &&
    switch(type, character = is.character(x), logical = is.logical(x),
      integer = is.numeric(x) && is.finite(x) && x == floor(x), FALSE)
}

.strategus_present <- function(x) !is.null(x) && length(x) > 0L

.strategus_outcome <- function(expr) {
  fail <- function() stop("Native outcome mapping requires one event concept with descendants, no mapping/exclusions, predicates, observation restriction or inclusion rules.", call. = FALSE)
  if (is.null(expr)) fail()
  domains <- c(ConditionOccurrence = "0", DrugExposure = "1", ProcedureOccurrence = "2",
               Measurement = "3", Observation = "4")
  entries <- expr$PrimaryCriteria$CriteriaList
  if (length(entries) != 1L || length(entries[[1L]]) != 1L ||
      !names(entries[[1L]]) %in% names(domains)) fail()
  domain <- names(entries[[1L]])
  criterion <- .circe_primary_spec(domain, entries[[1L]][[1L]])
  if (!is.list(criterion) || !identical(names(criterion), "CodesetId")) fail()
  sets <- Filter(function(s) identical(as.character(s$id), as.character(criterion$CodesetId)),
                 expr$ConceptSets)
  if (length(sets) != 1L) fail()
  items <- .ohdsi_concept_items(sets[[1L]]$expression)
  if (length(items) != 1L || items[[1L]]$is_excluded || items[[1L]]$include_mapped ||
      !items[[1L]]$include_descendants || items[[1L]]$concept_id <= 0L) fail()
  for (field in c("AdditionalCriteria", "InclusionRules", "CensoringCriteria"))
    if (.circe_has_content(expr[[field]])) fail()
  observation <- expr$PrimaryCriteria$ObservationWindow %||% list(PriorDays = 0, PostDays = 0)
  if (any(vapply(observation, function(v) !.strategus_scalar(v, "integer") || v != 0, logical(1)))) fail()
  for (field in c("PrimaryCriteriaLimit", "QualifiedLimit", "ExpressionLimit")) {
    limit <- if (field == "PrimaryCriteriaLimit") expr$PrimaryCriteria[[field]] else expr[[field]]
    if (!identical(tolower(limit$Type %||% "all"), "all"))
      stop("Native event outcome mapping cannot preserve First/Last outcome-cohort selection.", call. = FALSE)
  }
  check <- recipe_circe_check(expr)
  if (!isTRUE(check$supported)) {
    allowed <- c("All", "EntryCriterion", "Definition", "CollapseSettings",
                 "ExpressionLimit", "QualifiedLimit", "FirstLast")
    if (any(!check$issues$construct %in% allowed)) fail()
  }
  list(outcome_concept_id = items[[1L]]$concept_id, domain_code = unname(domains[[domain]]))
}

#' Read and run the served parts of a Strategus specification
#'
#' Reads the JSON analysis specification used by Strategus 1.6 and produces an
#' inspectable execution plan. Cohort definitions pass through the checked
#' Circe bridge. Known modules map to existing dsOMOP analyses; no upstream SQL,
#' R code, serialized function, module loader or execution settings are run.
#'
#' \code{recipe_read_strategus()} is local. Inspect \code{coverage} and
#' \code{unserved} before running. Every native analysis mapping is labelled
#' \code{mapped}: its dsOMOP estimand and protection contract apply. These are
#' descriptive adaptations, not a reproduction of all HADES results tables.
#' CohortGenerator definitions and protected cohort counts are supported.
#' Characterization target baselines map to the native descriptive Table 1;
#' custom FeatureExtraction selections are listed as unserved. Time-to-event
#' settings map to native day-offset histograms for simple event outcomes.
#' CohortIncidence designs map to native first-target-episode, full-window
#' descriptive incidence for simple descendant-concept outcomes, zero clean
#' windows and declared start/end offsets. Native strata refer to the index
#' episode; upstream calendar-period denominator splitting is unserved.
#'
#' Unsupported cohort clauses, non-neutral target restrictions, SQL-only
#' definitions, negative-control resources, cohort subsets, custom covariate
#' specifications, unsupported incidence settings and other modules are retained
#' in \code{unserved}. A refused cohort is never used as an unfiltered scope.
#' \code{unsupported = "error"} stops before any remote call if this list is
#' nonempty; \code{"report"} executes the served parts and returns the list.
#' Server publication and aggregate gates remain in force. Results contain
#' server table names and protected aggregate results, never membership rows.
#'
#' @param file_or_json A local JSON path, JSON string or parsed plain list.
#' @param prefix Prefix for generated population, output and server symbols.
#' @param specification Input accepted by \code{recipe_read_strategus()}, or its
#'   result. A previously read specification is recompiled before execution.
#' @param unsupported Whether to report unserved parts or stop before execution.
#' @param symbol Server OMOP connection symbol.
#' @param conns,datasources DataSHIELD connections, as in \code{recipe_execute()}.
#' @return Read: an \code{omop_strategus_spec} with \code{recipes}, \code{jobs},
#'   \code{coverage}, \code{unserved}, source hash and upstream version. Run: an
#'   \code{omop_strategus_result} with table symbols, protected \code{results},
#'   coverage and unserved records. Module-level source declarations are retained
#'   locally for audit; they are not sent to servers.
#' @seealso \code{\link{recipe_load_phenotype}}, \code{\link{recipe_import_circe}},
#'   \code{\link{ds.omop.analysis.run}}
#' @examples
#' \dontrun{
#' study <- recipe_read_strategus("analysisSpecifications.json")
#' study$coverage
#' result <- recipe_run_strategus(study, datasources = conns)
#' }
#' @export
recipe_read_strategus <- function(file_or_json, prefix = "strategus") {
  prefix <- .interop_prefix(prefix)
  source <- .ohdsi_read_definition(file_or_json)
  .studyLiteral(source)
  if (is.null(names(source)) || !is.list(source$moduleSpecifications))
    stop("Strategus specification requires moduleSpecifications and sharedResources objects.", call. = FALSE)
  records <- list(); jobs <- list(); recipes <- list(); expressions <- list()
  add <- function(path, module, status, reason, analysis = "", cohort_id = NA_integer_) {
    records[[length(records) + 1L]] <<- data.frame(path = path, module = module,
      status = status, analysis = analysis, cohort_id = cohort_id, reason = reason,
      stringsAsFactors = FALSE)
  }
  fields <- function(x, allowed, path, module, block = TRUE) {
    if (!is.list(x) || length(x) && is.null(names(x))) {
      add(path, module, "unserved", "Expected a named settings object."); return(FALSE)
    }
    unknown <- setdiff(names(x), c(allowed, "attr_class", "attr_row.names"))
    for (field in unknown) add(paste0(path, ".", field), module, "unserved",
      "This field has no dsOMOP adapter and is not executed.")
    !block || !length(unknown)
  }
  add_job <- function(path, module, cohort_id, analysis, params = list(), reason,
                      status = "mapped") {
    key <- as.character(cohort_id)
    if (is.null(recipes[[key]])) {
      add(path, module, "unserved", "Referenced cohort has no executable Circe recipe.",
          analysis, as.integer(cohort_id)); return(invisible(NULL))
    }
    jobs[[length(jobs) + 1L]] <<- list(module = module, path = path,
      cohort_id = as.integer(cohort_id), analysis = analysis, params = params)
    add(path, module, status, reason, analysis, as.integer(cohort_id))
  }
  fields(source, c("strategusVersion", "strategusPackageHash", "sharedResources",
    "moduleSpecifications"), "$", "Specification", block = FALSE)
  resources <- .strategus_records(source$sharedResources, "$.sharedResources")
  for (i in seq_along(resources)) {
    resource <- resources[[i]]; path <- paste0("$.sharedResources[", i, "]")
    fields(resource, c("cohortDefinitions", "cohortDefinitionSet", "subsetDefs", "cohortSubsets",
      "negativeControlOutcomes"), path, "SharedResources", block = FALSE)
    for (field in c("subsetDefs", "cohortSubsets", "negativeControlOutcomes"))
      if (.strategus_present(resource[[field]])) add(paste0(path, ".", field),
        "SharedResources", "unserved", "This shared-resource construction has no Strategus adapter; it is not generated.")
    definitions <- .strategus_records(resource$cohortDefinitions %||% resource$cohortDefinitionSet,
                                     paste0(path, ".cohortDefinitions"))
    for (j in seq_along(definitions)) {
      definition <- definitions[[j]]; at <- paste0(path, ".cohortDefinitions[", j, "]")
      id <- .interop_ids(definition$cohortId, paste0(at, ".cohortId"))
      if (length(id) != 1L) stop("Each Strategus cohortId must be scalar.", call. = FALSE)
      key <- as.character(id)
      if (key %in% names(expressions)) stop("Duplicate Strategus cohort ID: ", key, ".", call. = FALSE)
      expressions[key] <- list(NULL)
      if (!fields(definition, c("cohortId", "cohortName", "cohortDefinition", "json", "sql"),
                  at, "CohortDefinitions")) next
      json <- definition$cohortDefinition %||% definition$json
      if (is.null(json) || is.character(json) && (length(json) != 1L || is.na(json) || !nzchar(json))) {
        add(at, "CohortDefinitions", "unserved", "No Circe JSON; SQL-only definitions are not executed.", cohort_id = id)
        next
      }
      expr <- tryCatch(.ohdsi_read_definition(json), error = function(e) NULL)
      if (is.null(expr)) {
        add(at, "CohortDefinitions", "unserved", "Invalid Circe JSON definition.", cohort_id = id); next
      }
      expressions[[key]] <- expr
      check <- recipe_circe_check(expr)
      if (!isTRUE(check$supported)) {
        for (k in seq_len(nrow(check$issues))) add(paste0(at, check$issues$path[[k]]),
          "CohortDefinitions", "unserved", paste(check$issues$construct[[k]], check$issues$remedy[[k]], sep = ": "), cohort_id = id)
        next
      }
      pop <- recipe_import_circe(expr, id = paste0(prefix, "_", id),
        label = definition$cohortName %||% paste("Cohort", id))
      recipes[[key]] <- .interop_cohort_recipe(list(pop))
      add(at, "CohortDefinitions", "supported", "Checked Circe definition; server-side membership recipe.", cohort_id = id)
      if (.strategus_present(definition$sql)) add(paste0(at, ".sql"),
        "CohortDefinitions", "supported", "Companion SQL is ignored; the complete Circe JSON defines the cohort.", cohort_id = id)
    }
  }
  modules <- .strategus_records(source$moduleSpecifications, "$.moduleSpecifications")
  for (i in seq_along(modules)) {
    module <- modules[[i]]; path <- paste0("$.moduleSpecifications[", i, "]")
    if (!.strategus_scalar(module$module)) stop(path, ".module must be a scalar name.", call. = FALSE)
    name <- module$module; settings <- module$settings %||% list()
    if (!fields(module, c("module", "settings", "modulePackage", "modulePackageVersion", "modulePackageHash"), path, name)) next
    at <- paste0(path, ".settings")
    if (name == "CohortGeneratorModule") {
      if (!fields(settings, "generateStats", at, name)) next
      if (!is.null(settings$generateStats) && !.strategus_scalar(settings$generateStats, "logical")) {
        add(paste0(at, ".generateStats"), name, "unserved", "generateStats must be a JSON Boolean."); next
      }
      add(path, name, "supported", "Shared Circe cohort definitions are generated by the recipe execution path.")
      if (isTRUE(settings$generateStats %||% TRUE)) {
        for (id in names(recipes)) add_job(paste0(at, ".generateStats"), name, id,
          "dsomop:ohdsi.cohort_diagnostics.cohort_count", reason = "Protected distinct-subject and entry counts.", status = "supported")
        add(paste0(at, ".generateStats.inclusionStatistics"), name, "unserved",
          "Upstream per-inclusion-rule statistics are not generated; cohort counts are served.")
      }
    } else if (name == "CharacterizationModule") {
      .strategus_characterization(settings, at, name, recipes, expressions, fields, add, add_job)
    } else if (name == "CohortIncidenceModule") {
      if (fields(settings, "irDesign", at, name))
        .strategus_incidence(settings$irDesign, paste0(at, ".irDesign"), name,
          expressions, fields, add, add_job)
    } else {
      add(path, name, "unserved", "This Strategus module has no dsOMOP execution adapter.")
    }
  }
  coverage <- if (length(records)) do.call(rbind, records) else data.frame(
    path = character(), module = character(), status = character(), analysis = character(),
    cohort_id = integer(), reason = character())
  rownames(coverage) <- NULL
  structure(list(recipes = recipes, jobs = jobs, coverage = coverage,
    unserved = coverage[coverage$status == "unserved", , drop = FALSE],
    source = source, prefix = prefix, source_sha256 = .circe_hash(.jcsCanonical(source)),
    strategus_version = source$strategusVersion %||% NA_character_,
    adapter_version = "dsomop-strategus-1"), class = "omop_strategus_spec")
}

.strategus_characterization <- function(settings, at, module, recipes, expressions,
                                        fields, add, add_job) {
  allowed <- c("analysis", "minCharacterizationMean", "mode", "minSMD",
               "minCovariateCount", "minTargetSize", "minCaseSize", "outputTable")
  if (!fields(settings, allowed, at, module)) return(invisible(NULL))
  # Upstream filtering thresholds are not disclosure policies and cannot change
  # dsOMOP's release gate. Nonzero values are reported, never passed as policy.
  for (f in c("minCharacterizationMean", "minSMD", "minCovariateCount", "minTargetSize", "minCaseSize"))
    if (!is.null(settings[[f]]) && !identical(as.numeric(settings[[f]]), 0))
      add(paste0(at, ".", f), module, "unserved", "This upstream result filter is not applied; existing dsOMOP aggregate gates govern release.")
  if (!is.null(settings$mode) && !identical(settings$mode, "CohortIncidence"))
    add(paste0(at, ".mode"), module, "unserved",
      "Upstream execution mode is not applied; only the declared native descriptive analyses are run.")
  analysis <- settings$analysis
  components <- c("targetBaselineSettings", "timeToEventSettings", "dechallengeRechallengeSettings",
    "riskFactorSettings", "caseSeriesSettings", "cohortIncidenceSettings")
  if (!fields(analysis, c(components, "characterizationTargetLookup"), paste0(at, ".analysis"), module))
    return(invisible(NULL))
  targets <- .strategus_records(analysis$characterizationTargetLookup,
                               paste0(at, ".analysis.characterizationTargetLookup"))
  lookup <- list()
  neutral <- list(limitToFirstInNDays = 0, minPriorObservation = 0, nestingCohortId = 0,
    minAge = 0, maxAge = 9999, studyStart = "", studyEnd = "", genderConceptIds = "")
  for (i in seq_along(targets)) {
    target <- targets[[i]]; path <- paste0(at, ".analysis.characterizationTargetLookup[", i, "]")
    if (!fields(target, c("targetId", "characterizationTargetId", names(neutral), components), path, module)) next
    id <- .interop_ids(target$targetId, paste0(path, ".targetId"))
    target_id <- .interop_ids(target$characterizationTargetId, paste0(path, ".characterizationTargetId"))
    if (length(id) != 1L || length(target_id) != 1L) stop("Characterization target IDs must be scalar.", call. = FALSE)
    if (as.character(target_id) %in% names(lookup)) stop("Duplicate characterizationTargetId.", call. = FALSE)
    bad <- names(neutral)[vapply(names(neutral), function(f) {
      value <- target[[f]]
      !is.null(value) && !identical(as.character(unlist(value)), as.character(neutral[[f]]))
    }, logical(1))]
    for (f in bad) add(paste0(path, ".", f), module, "unserved",
      "This target restriction has no adapter; this target is not analyzed.", cohort_id = id)
    if (length(bad)) next
    lookup[[as.character(target_id)]] <- id
    add_job(path, module, id, "dsomop:ohdsi.characterization.c_cohort_counts",
      reason = "Protected counts for the unchanged target cohort.", status = "supported")
  }
  for (component in components) {
    entries <- .strategus_records(analysis[[component]], paste0(at, ".analysis.", component))
    for (i in seq_along(entries)) {
      entry <- entries[[i]]; path <- paste0(at, ".analysis.", component, "[", i, "]")
      if (!component %in% c("targetBaselineSettings", "timeToEventSettings")) {
        add(path, module, "unserved", "This Characterization component has no Strategus adapter."); next
      }
      permitted <- c("characterizationTargetIds", if (component == "targetBaselineSettings") "covariateSettings" else "outcomeIds")
      if (!fields(entry, permitted, path, module)) next
      ids <- .interop_ids(entry$characterizationTargetIds, paste0(path, ".characterizationTargetIds"))
      for (target_id in ids) {
        id <- lookup[[as.character(target_id)]]
        if (is.null(id)) {
          add(path, module, "unserved", "Characterization target is absent or has unsupported restrictions."); next
        }
        if (component == "targetBaselineSettings") {
          add_job(path, module, id, "dsomop:fe.table1", reason = paste0(
            "Native descriptive Table 1: demographics, condition/drug prevalence and age/Charlson distributions; ",
            "native observation scope and default top-20 limits apply."))
          if (.strategus_present(entry$covariateSettings)) add(paste0(path, ".covariateSettings"),
            module, "unserved", "Custom covariate selections, temporal windows and serialized extractors are not reproduced by native Table 1.", cohort_id = id)
        } else {
          outcomes <- .interop_ids(entry$outcomeIds, paste0(path, ".outcomeIds"))
          for (outcome_id in outcomes) {
            params <- tryCatch(.strategus_outcome(expressions[[as.character(outcome_id)]]),
              error = function(e) { add(path, module, "unserved", conditionMessage(e), cohort_id = id); NULL })
            if (!is.null(params)) add_job(path, module, id, "dsomop:char.time_to_event",
              c(params, list(time_scale = "1", first_occurrence_only = "0")),
              reason = "Native event-record day-offset histogram over target episodes; protected contributions and native event-source semantics apply.")
          }
        }
      }
    }
  }
}

.strategus_incidence <- function(design, at, module, expressions, fields, add, add_job) {
  if (!fields(design, c("targetDefs", "outcomeDefs", "timeAtRiskDefs", "analysisList",
    "strataSettings", "subgroupDefs", "studyWindow"), at, module)) return(invisible(NULL))
  for (f in c("subgroupDefs", "studyWindow")) if (.strategus_present(design[[f]])) {
    add(paste0(at, ".", f), module, "unserved", "This incidence population/time restriction has no adapter; this design is not run.")
    return(invisible(NULL))
  }
  targets <- .strategus_records(design$targetDefs, paste0(at, ".targetDefs"))
  outcomes <- .strategus_records(design$outcomeDefs, paste0(at, ".outcomeDefs"))
  windows <- .strategus_records(design$timeAtRiskDefs, paste0(at, ".timeAtRiskDefs"))
  index <- function(records, field) {
    ids <- vapply(records, function(x) {
      id <- .interop_ids(x$id, paste0(at, ".", field, ".id"))
      if (length(id) != 1L) stop("Incidence definition IDs must be scalar.", call. = FALSE)
      as.character(id)
    }, character(1))
    if (anyDuplicated(ids)) stop("Duplicate incidence definition ID.", call. = FALSE)
    stats::setNames(records, ids)
  }
  targets <- index(targets, "targetDefs"); outcomes <- index(outcomes, "outcomeDefs")
  windows <- index(windows, "timeAtRiskDefs")
  strata <- design$strataSettings %||% list()
  if (!fields(strata, c("byAge", "byGender", "byYear"), paste0(at, ".strataSettings"), module)) return(invisible(NULL))
  if (any(!vapply(strata[intersect(names(strata), c("byAge", "byGender", "byYear"))],
                 .strategus_scalar, logical(1), type = "logical"))) {
    add(paste0(at, ".strataSettings"), module, "unserved", "Stratification switches must be JSON Booleans.")
    return(invisible(NULL))
  }
  if (isTRUE(strata$byAge)) {
    add(paste0(at, ".strataSettings.byAge"), module, "unserved",
      "Upstream age bands have no exact native adapter; the design is not run.")
    return(invisible(NULL))
  }
  analyses <- .strategus_records(design$analysisList, paste0(at, ".analysisList"))
  for (i in seq_along(analyses)) {
    analysis <- analyses[[i]]; path <- paste0(at, ".analysisList[", i, "]")
    if (!fields(analysis, c("targets", "outcomes", "tars"), path, module)) next
    target_ids <- .interop_ids(analysis$targets, paste0(path, ".targets"))
    outcome_ids <- .interop_ids(analysis$outcomes, paste0(path, ".outcomes"))
    tar_ids <- .interop_ids(analysis$tars, paste0(path, ".tars"))
    for (target_id in target_ids) for (outcome_id in outcome_ids) for (tar_id in tar_ids) {
      target <- targets[[as.character(target_id)]]; outcome <- outcomes[[as.character(outcome_id)]]
      window <- windows[[as.character(tar_id)]]
      if (is.null(target) || is.null(outcome) || is.null(window)) {
        add(path, module, "unserved", "Referenced target, outcome or time-at-risk definition is absent."); next
      }
      if (!fields(target, c("id", "name"), paste0(at, ".targetDefs[", target_id, "]"), module) ||
          !fields(outcome, c("id", "name", "cohortId", "cleanWindow"), paste0(at, ".outcomeDefs[", outcome_id, "]"), module) ||
          !fields(window, c("id", "name", "start", "end"), paste0(at, ".timeAtRiskDefs[", tar_id, "]"), module)) next
      clean <- outcome$cleanWindow %||% 0
      if (!.strategus_scalar(clean, "integer") || clean != 0) {
        add(paste0(at, ".outcomeDefs[", outcome_id, "].cleanWindow"), module, "unserved",
          "Only cleanWindow=0 maps to native descriptive incidence; clean-period subtraction is not performed.", cohort_id = target_id)
        next
      }
      valid <- TRUE
      for (anchor in c("start", "end")) {
        w <- window[[anchor]]
        if (!fields(w, c("dateField", "offset"), paste0(path, ".", anchor), module) ||
            !.strategus_scalar(w$dateField) || !w$dateField %in% c("start", "end") ||
            !.strategus_scalar(w$offset, "integer") || abs(w$offset) > .Machine$integer.max) valid <- FALSE
      }
      if (!valid) { add(path, module, "unserved", "Time-at-risk anchors need start/end and integer day offsets."); next }
      if (identical(window$start$dateField, window$end$dateField) &&
          window$start$offset > window$end$offset) {
        add(path, module, "unserved", "Time-at-risk start exceeds the end on the same anchor."); next
      }
      outcome_cohort <- .interop_ids(outcome$cohortId, paste0(path, ".outcome.cohortId"))
      if (length(outcome_cohort) != 1L) stop("Outcome cohortId must be scalar.", call. = FALSE)
      params <- tryCatch(.strategus_outcome(expressions[[as.character(outcome_cohort)]]),
        error = function(e) { add(path, module, "unserved", conditionMessage(e), cohort_id = target_id); NULL })
      if (is.null(params)) next
      params <- c(params, list(tar_start_offset = as.integer(window$start$offset),
        tar_end_offset = as.integer(window$end$offset), tar_anchor_start = window$start$dateField,
        tar_anchor_end = window$end$dateField, clean_window = 0L,
        strat_by_gender = if (isTRUE(strata$byGender)) "1" else "0",
        strat_by_year = if (isTRUE(strata$byYear)) "1" else "0"))
      add_job(path, module, target_id, "dsomop:incidence.rate", params,
        reason = "Native descriptive incidence: first target episode, full-window person-days, event-concept outcomes and index-based strata; no HADES period splitting or recurrent-cohort estimand.")
      add(paste0(path, ".estimand"), module, "unserved",
        "Upstream cohort-era outcome counting, recurrent-target risk time and calendar-period denominator splitting are not reproduced by the native descriptive adaptation.", cohort_id = target_id)
    }
  }
}

#' @rdname recipe_read_strategus
#' @export
recipe_run_strategus <- function(specification, unsupported = c("report", "error"),
                                 symbol = "omop", conns = NULL, datasources = NULL) {
  unsupported <- match.arg(unsupported)
  spec <- if (inherits(specification, "omop_strategus_spec")) {
    recipe_read_strategus(specification$source, prefix = specification$prefix)
  } else recipe_read_strategus(specification)
  if (unsupported == "error" && nrow(spec$unserved)) stop(
    "Strategus specification contains ", nrow(spec$unserved),
    " unserved construct(s); inspect recipe_read_strategus()$unserved before execution.", call. = FALSE)
  conns <- .datasources_arg(datasources, conns, "recipe_run_strategus")
  cohorts <- stats::setNames(character(length(spec$recipes)), names(spec$recipes))
  for (id in names(spec$recipes)) {
    recipe <- spec$recipes[[id]]
    output <- names(recipe$outputs)[[1L]]
    table <- paste0(spec$prefix, "_cohort_", id)
    recipe_execute(recipe, out = stats::setNames(table, output), symbol = symbol, conns = conns)
    cohorts[[id]] <- table
  }
  results <- lapply(spec$jobs, function(job) ds.omop.analysis.run(job$analysis,
    params = job$params, tables = unname(cohorts[[as.character(job$cohort_id)]]),
    symbol = symbol, conns = conns))
  names(results) <- paste0("analysis_", seq_along(results))
  structure(list(cohorts = cohorts, results = results, jobs = spec$jobs,
    coverage = spec$coverage, unserved = spec$unserved,
    source_sha256 = spec$source_sha256, strategus_version = spec$strategus_version,
    adapter_version = spec$adapter_version), class = "omop_strategus_result")
}
