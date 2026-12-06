.QUERYLIBRARY_SUMMARY_COMMIT <-
  "df8a21074b08519e581ca1afb7510468538117a4"
.QUERYLIBRARY_SUMMARY_REPOSITORY <- "https://github.com/OHDSI/QueryLibrary"

.querylibrary_summary_metadata <- function() {
  vocabulary_ids <- c(
    "C01", "C02", "C03", "C04", "C05", "C06", "C07", "C08", "C09",
    "C10", "C11", "D01", "D02", "D03", "D04", "D05", "D06", "D07",
    "D08", "D09", "D10", "D11", "D14", "D15", "D16", "D17", "D18",
    "D19", "D20", "D22", "D24", "D25", "D26", "D27", "DEX12", "G01",
    "G02", "G04", "G05", "G06", "G07", "G08", "G09", "G10", "G11",
    "G12", "G13", "G14", "G15", "G16", "G17", "O01", "P02"
  )
  c(
    CS01 = paste0(
      "institutional care_site aggregate; use a separately reviewed gated ",
      "metadata/aggregate path, not the typed redesign path"
    ),
    stats::setNames(
      rep.int(
        paste0(
          "vocabulary/reference question; use reviewed dsOMOP vocabulary ",
          "tools, not the typed redesign path"
        ),
        length(vocabulary_ids)
      ),
      vocabulary_ids
    )
  )
}

.querylibrary_summary_groups <- function() {
  list(
    list(
      family = "distinct_person_count", statistic = "count",
      reducer = "any", reduction_unit = "one_boolean_per_person",
      ids = c(
        "CO11", "DER09", "DEX21", "DEX22", "OP01", "OP03", "OP04",
        "PE02"
      )
    ),
    list(
      family = "fixed_domain_person_histogram",
      statistic = "categorical_histogram", reducer = "presence",
      reduction_unit = "deduplicated_person_category_pairs",
      ids = c(
        "CS02", "CE06", "CE07", "CE10", "CO24", "COC11",
        "DER26", "DEX01", "DEX04", "DEX10", "DEX19", "DEX40", "DEX42",
        "OP16", "PE03", "PE07", "PE11"
      )
    ),
    list(
      family = "fixed_domain_person_histogram",
      statistic = "categorical_histogram", reducer = "first",
      reduction_unit = "one_chronologically_first_category_per_person",
      order_by_required = TRUE, ids = "COC01"
    ),
    list(
      family = "binary_rate", statistic = "binary_rate",
      reducer = "any",
      reduction_unit =
        "one_denominator_and_one_numerator_boolean_per_person",
      ids = c(
        "COC05", "COC09", "DER05", "DER06", "DEX11", "DEX14", "DEX20"
      )
    ),
    list(
      family = "person_mean", statistic = "mean",
      reducer = "mean",
      reduction_unit = "one_reduced_value_per_person",
      ids = c("CO08", "DRC03", "DER03", "DER07", "DEX16", "OP05", "OP06")
    ),
    list(
      family = "numeric_histogram",
      statistic = "numeric_histogram", reducer = "mean",
      reduction_unit = "one_binned_reduced_value_per_person",
      ids = c(
        "CE01", "CE02", "CE03", "CE08", "CE13", "CE16", "CE17", "CO01",
        "CO05", "CO07", "CO15", "CO17", "CO21", "CO25", "COC02", "COC06",
        "COC10", "DER13", "DER15", "DER18", "DEX02", "DEX03", "DEX07",
        "DEX08", "DEX09", "DEX15", "DEX23", "DEX24", "DEX29", "DEX31",
        "DEX34", "DEX35", "DEX36", "DEX37", "DRC01", "DRC07", "OP02",
        "OP07", "OP08", "OP12", "OP14", "OP15", "OP19", "OP20", "PE06",
        "PE09", "PE10", "PE12", "PP01"
      )
    ),
    list(
      family = "numeric_histogram",
      statistic = "numeric_histogram", reducer = "first",
      reduction_unit = "one_chronologically_first_binned_value_per_person",
      ids = c(
        "CE12", "CO02", "CO13", "DER11", "DER23", "DEX27", "DEX41",
        "OP13"
      )
    ),
    list(
      family = "numeric_histogram",
      statistic = "numeric_histogram", reducer = "last",
      reduction_unit = "one_chronologically_last_binned_value_per_person",
      ids = c("CE11", "CO12", "DER10", "DEX26", "OP11")
    ),
    list(
      family = "numeric_histogram",
      statistic = "numeric_histogram", reducer = "records",
      reduction_unit = "all_ordered_records_with_person_support", order_by_required = TRUE,
      ids = c(
        "CE05", "CO09", "CO19", "CO23", "DER17", "DEX33", "OP10",
        "OP17", "OP18"
      )
    ),
    list(
      family = "record_count", statistic = "record_count",
      reducer = "records",
      reduction_unit = "all_records_with_person_support",
      ids = c("CO10", "CO18", "DER08", "DEX25")
    ),
    list(
      family = "fixed_domain_record_histogram",
      statistic = "categorical_histogram", reducer = "records",
      reduction_unit = "all_ordered_records_with_person_support", order_by_required = TRUE,
      ids = c(
        "CE04", "CE09", "CO03", "CO04", "CO14", "CO22", "DER12",
        "DER21", "DEX05", "DEX13", "DEX18", "DEX28", "DEX39"
      )
    ),
    list(
      family = "distinct", statistic = "distinct",
      reducer = "distinct",
      reduction_unit = "distinct_person_category_pairs", ids = "DEX06"
    ),
    list(
      family = "fixed_public_source_histogram",
      statistic = "categorical_histogram", reducer = "records",
      reduction_unit = "all_ordered_records_with_person_support", order_by_required = TRUE,
      redesign_scope = "public_domain_aggregate",
      ids = c("CO20", "DEX17", "DEX38", "PP02")
    ),
    list(
      family = "coarse_public_geography_histogram",
      statistic = "numeric_histogram", reducer = "mean",
      reduction_unit = "one_binned_reduced_value_per_person",
      redesign_scope = "coarse_public_geography", ids = "PE08"
    ),
    list(
      family = "private_rows_person_count", statistic = "count", reducer = "any",
      reduction_unit = "one_boolean_per_person",
      redesign_scope = "aggregate_of_private_rows", ids = c("COC07", "COC08")
    ),
    list(
      family = "private_rows_numeric_histogram", statistic = "numeric_histogram",
      reducer = "mean", reduction_unit = "one_binned_reduced_value_per_person",
      redesign_scope = "aggregate_of_private_rows",
      ids = c("CO16", "DER14", "DER16", "DEX30", "DEX32", "DEX43", "OP09")
    )
  )
}

.querylibrary_summary_unavailable <- function() {
  list(
    metadata_reference = .querylibrary_summary_metadata(),
    held_back = stats::setNames(character(0), character(0)),
    blocked = c(
      CO06 = "single-patient result; retain privately through a typed recipe",
      DER01 = "single-era event rows; retain privately through a typed recipe",
      DER02 = "single-event result; retain privately through a typed recipe",
      DER04 = "single-patient result; retain privately through a typed recipe"
    )
  )
}

.querylibrary_summary_automatic <- function() {
  legacy <- c(
    PE06 = "dsomop:person.year_of_birth_distribution",
    PE12 = "dsomop:person.year_of_birth_distribution",
    PE11 = "dsomop:person.birth_month_distribution",
    CO01 = "dsomop:condition.duration_stats",
    CE01 = "dsomop:condition_era.length_stats",
    DEX23 = "dsomop:drug.days_supply_stats",
    DEX24 = "dsomop:drug.days_supply_stats",
    DEX34 = "dsomop:drug.quantity_stats",
    DEX35 = "dsomop:drug.quantity_stats",
    OP20 = "dsomop:observation_period.length_by_gender",
    DRC01 = "dsomop:drug_cost.cost_per_unit_stats",
    DRC03 = "dsomop:drug_cost.out_of_pocket_stats"
  )
  reviewed <- c(
    "CE01", "CE02", "CE03", "CE04", "CE05", "CE09", "CE10", "CE11", "CE12", "CE13",
    "CE16", "CE17", "CO01", "CO02", "CO03", "CO04", "CO05", "CO09", "CO10", "CO11",
    "CO12", "CO13", "CO14", "CO15", "CO16", "CO17", "CO18", "CO19", "CO20", "CO21",
    "CO22", "CO23", "CO24", "CO25", "CS02", "DER03", "DER08", "DER09", "DER10", "DER11",
    "DER12", "DER13", "DER14", "DER15", "DER16", "DER17", "DER18", "DER21", "DER23", "DER26",
    "DEX01", "DEX02", "DEX03", "DEX04", "DEX05", "DEX06", "DEX07", "DEX08", "DEX09", "DEX13",
    "DEX17", "DEX18", "DEX23", "DEX24", "DEX25", "DEX26", "DEX27", "DEX28", "DEX29", "DEX30",
    "DEX31", "DEX32", "DEX33", "DEX34", "DEX35", "DEX36", "DEX37", "DEX38", "DEX39", "DEX41",
    "DEX42", "DEX43", "DRC01", "DRC03", "DRC07", "OP01", "OP02", "OP03", "OP04", "OP05",
    "OP06", "OP07", "OP08", "OP09", "OP10", "OP11", "OP12", "OP13", "OP14", "OP15",
    "OP16", "OP17", "OP18", "OP19", "OP20", "PE02", "PE03", "PE06", "PE07", "PE08",
    "PE09", "PE10", "PE11", "PE12", "PP01", "PP02"
  )
  reviewed <- c(reviewed, "DEX22", "DEX40", "DER07", "CE06",
    "CE07", "CE08", "CO07", "CO08", "DER05", "DER06", "DEX10", "DEX11",
    "DEX14", "DEX15", "DEX16", "DEX19", "DEX20", "DEX21", "COC01", "COC02",
    "COC05", "COC06", "COC07", "COC08", "COC09", "COC10", "COC11")
  ids <- c(reviewed, names(.querylibrary_summary_unavailable()$metadata_reference))
  automatic <- stats::setNames(paste0("dsomop:querylibrary.", ids), ids)
  automatic[names(legacy)] <- legacy
  automatic
}

.querylibrary_summary_catalog_data <- function(include_unavailable = FALSE) {
  groups <- .querylibrary_summary_groups()
  rows <- lapply(groups, function(group) {
    data.frame(
      upstream_id = group$ids,
      status = "executable_redesign",
      family = group$family,
      statistic = group$statistic,
      reducer = group$reducer,
      reduction_unit = group$reduction_unit,
      order_by_required = identical(group$order_by_required, TRUE),
      redesign_scope = group$redesign_scope %||% "nfilter_aggregate",
      reason = NA_character_,
      literal_upstream_sql_authorized = FALSE,
      source_commit = .QUERYLIBRARY_SUMMARY_COMMIT,
      stringsAsFactors = FALSE
    )
  })
  result <- do.call(rbind, rows)
  if (isTRUE(include_unavailable)) {
    unavailable <- .querylibrary_summary_unavailable()
    available_statuses <- names(unavailable)[vapply(
      unavailable, length, integer(1L)
    ) > 0L]
    extra <- do.call(rbind, lapply(available_statuses, function(status) {
      values <- unavailable[[status]]
      data.frame(
        upstream_id = names(values), status = status,
        family = NA_character_, statistic = NA_character_,
        reducer = NA_character_, reduction_unit = NA_character_,
        order_by_required = FALSE,
        redesign_scope = if (identical(status, "blocked")) "private_assignment" else "public_reference",
        reason = unname(values), literal_upstream_sql_authorized = FALSE,
        source_commit = .QUERYLIBRARY_SUMMARY_COMMIT,
        stringsAsFactors = FALSE
      )
    }))
    result <- rbind(result, extra)
  }
  result$source_url <- paste0(
    .QUERYLIBRARY_SUMMARY_REPOSITORY, "/tree/",
    .QUERYLIBRARY_SUMMARY_COMMIT
  )
  automatic <- .querylibrary_summary_automatic()
  result$automatic_equivalent <- unname(automatic[result$upstream_id])
  result$disclosure_class <- ifelse(
    result$status == "metadata_reference",
    ifelse(result$upstream_id == "CS01", "structural_metadata", "public_vocabulary"),
    ifelse(result$status == "blocked", "private_person_or_event_rows",
      ifelse(result$redesign_scope == "aggregate_of_private_rows", "private_rows_with_admitted_aggregate",
        ifelse(result$redesign_scope == "public_domain_aggregate", "source_labels_with_public_domain_aggregate",
          ifelse(result$redesign_scope == "coarse_public_geography", "fine_geography_with_coarse_aggregate", "patient_aggregate")))))
  result$potentially_disclosive <- result$status != "metadata_reference" | result$upstream_id == "CS01"
  result$release_rule <- ifelse(
    result$status == "metadata_reference",
    ifelse(result$upstream_id == "CS01", "structural_count_whole_table_nfilter", "closed_vocabulary_tables"),
    ifelse(result$status == "blocked", "private_typed_recipe_assignment",
           "nfilter_summary"))
  result$output_semantics <- ifelse(
    result$redesign_scope == "aggregate_of_private_rows",
    "nfilter aggregate of privately prepared rows; original rows are not released.",
    ifelse(result$redesign_scope == "public_domain_aggregate",
      "Only declared public labels and record counts with distinct-person support are returned.",
      ifelse(result$redesign_scope == "coarse_public_geography",
        "Protected numeric ZIP-prefix bands of width 100; original ZIPs are not released.",
        "A declared primitive redesign; the upstream SQL and output schema are not executed.")))
  closed <- .omopClosedAnalyses()
  ids <- paste0("dsomop:querylibrary.", result$upstream_id)
  unavailable <- ids %in% names(closed)
  result$status[unavailable] <- "blocked"
  result$reason[unavailable] <- unname(closed[ids[unavailable]])
  result$release_rule[unavailable] <- "closed"
  if (!include_unavailable) result <- result[!unavailable, , drop = FALSE]
  result <- result[order(result$upstream_id, method = "radix"), , drop = FALSE]
  rownames(result) <- NULL
  result
}

.querylibrary_summary_prepare <- function(redesign, datasources, symbol) {
  preparation <- redesign$preparation
  if (is.null(preparation)) {
    automatic <- .querylibrary_summary_automatic()[redesign$upstream_id]
    stop("Pass x (an assigned OMOP table) or create the ",
         "redesign with omop_querylibrary_summary(..., preparation = <recipe>) ",
         "so the release can prepare its input.",
         if (!is.na(automatic)) paste0(
           " QueryLibrary ", redesign$upstream_id, " also has a protected variant ",
           "with no preparation via ds.omop.analysis.run(\"",
           automatic, "\")."), call. = FALSE)
  }
  plan <- if (inherits(preparation, "omop_recipe")) {
    .recipe_plan_auto(preparation)
  } else preparation
  if (!is.list(plan$outputs) || length(plan$outputs) != 1L) {
    stop("The redesign preparation must have exactly one output.",
         call. = FALSE)
  }
  temporary <- .generate_symbol("dsOsummary")
  published <- .quiet_aliases(ds.omop.plan.execute(
    plan, out = stats::setNames(temporary, names(plan$outputs)),
    symbol = symbol, conns = datasources
  ))
  if (is.character(published) && length(published) == 1L) {
    return(unname(published[[1L]]))
  }
  # Fresh destination allocation can differ across sites. A table summary accepts
  # one shared input symbol, so inspect the returned inventory before releasing.
  owned <- lapply(published, function(x) {
    unlist(.plan_inventory_symbols(x), use.names = FALSE)
  })
  if (setequal(names(owned), names(datasources)) &&
      all(lengths(owned) == 1L) && length(unique(unlist(owned))) == 1L) {
    return(unname(owned[[1L]][[1L]]))
  }
  for (site in names(owned)) {
    .plan_remove_output_symbols(datasources[site], list(prepared = owned[[site]]),
                                verify = TRUE)
  }
  stop("Summary preparation did not publish one common input symbol across sites.",
       call. = FALSE)
}

.querylibrary_summary_remove <- function(datasources, symbol) {
  .plan_remove_output_symbols(datasources, list(prepared = symbol))
  invisible(NULL)
}


#' List typed QueryLibrary summary mappings
#' @param include_unavailable Include reference and private-row questions.
#' @return Public mapping table with direct catalogue equivalents.
#' @export
omop_querylibrary_summary_catalog <- function(include_unavailable = FALSE) {
  .querylibrary_summary_catalog_data(include_unavailable)
}

#' Prepare a typed QueryLibrary summary specification
#' @param upstream_id Pinned QueryLibrary question ID.
#' @param variable,levels,breaks,lower,upper,positive,order_by Summary parameters.
#' @param preparation Optional recipe or plan with one private output.
#' @return An omop_querylibrary_summary specification.
#' @export
omop_querylibrary_summary <- function(upstream_id, variable = NULL, levels = NULL,
    breaks = NULL, lower = NULL, upper = NULL, positive = NULL, order_by = NULL,
    preparation = NULL) {
  .omopRefuseClosedAnalysis(paste0("querylibrary.", toupper(upstream_id)))
  catalog <- omop_querylibrary_summary_catalog()
  entry <- catalog[catalog$upstream_id == toupper(upstream_id), , drop = FALSE]
  if (nrow(entry) != 1L) stop("No typed mapping for this QueryLibrary question; use its direct catalogue entry.", call. = FALSE)
  if (toupper(upstream_id) == "PE08") {
    if (is.null(breaks)) breaks <- seq(0, 1000, 100)
    if (!identical(as.numeric(breaks), seq(0, 1000, 100)))
      stop("PE08 requires fixed ZIP-prefix boundaries seq(0, 1000, 100).", call. = FALSE)
  }
  summary <- omop_summary(entry$statistic, variable, levels, breaks, lower, upper,
    positive, reducer = entry$reducer, order_by = order_by)
  structure(list(upstream_id = toupper(upstream_id), summary = summary,
    preparation = preparation), class = "omop_querylibrary_summary")
}

#' Run a typed QueryLibrary summary
#' @param x Shared server table symbol; omitted when preparation is supplied.
#' @param redesign Specification from omop_querylibrary_summary().
#' @param datasources Named DataSHIELD connections.
#' @param type Result view: both, split or combine.
#' @param symbol OMOP connection symbol used for preparation.
#' @return A dsomop_result.
#' @export
ds.omop.querylibrary.summary <- function(x = NULL, redesign, datasources = NULL,
                                         type = "both", symbol = "omop") {
  if (missing(redesign) && inherits(x, "omop_querylibrary_summary")) { redesign <- x; x <- NULL }
  if (!inherits(redesign, "omop_querylibrary_summary")) stop("Invalid summary mapping.", call. = FALSE)
  .omopRefuseClosedAnalysis(paste0("querylibrary.", redesign$upstream_id))
  datasources <- .resolve_datasources(datasources, symbol = symbol)
  if (is.null(x)) {
    x <- .querylibrary_summary_prepare(redesign, datasources, symbol)
    on.exit(.querylibrary_summary_remove(datasources, x), add = TRUE)
  }
  ds.omop.table.summary(x, redesign$summary, datasources, type)
}
