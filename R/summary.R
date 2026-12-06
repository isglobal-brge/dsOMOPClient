# Typed aggregates use the server's ordinary nfilter controls.
.SUMMARY_STATISTICS <- c("count", "record_count", "categorical_histogram",
                         "numeric_histogram", "distinct", "mean", "quantiles", "range", "binary_rate")

#' Describe a summary of a private OMOP table
#'
#' Repeated records may be reduced per person before aggregation. Histograms
#' withhold the whole table if a nonzero cell has insufficient person support.
#' Numerical summaries use dsBase's nfilter.tab and fixed quantile probabilities.
#' @param statistic One of count, record_count, categorical_histogram,
#'   numeric_histogram, distinct, mean, quantiles, range or binary_rate.
#'   Range uses dsBase::rangeDS under datashield.seed; extreme dates are closed.
#' @param variable Column to summarize; identifiers cannot be summary values.
#' @param levels Requested categorical labels.
#' @param breaks Numeric, Date or UTC datetime histogram boundaries.
#' @param lower,upper Optional clipping bounds for the mean estimand.
#' @param positive Values counted as positive in a binary rate.
#' @param reducer Longitudinal reducer: presence, records, mean, median, min,
#'   max, mode, first, last, any or all, as appropriate for the statistic.
#' @param order_by Ordering column for first/last reducers.
#' @param denominator Binary denominator: all_persons or nonmissing.
#' @param method dsBase histogram method: smallCellsRule, deterministic or probabilistic.
#' @param k Neighbour count for deterministic anonymisation (default 3).
#' @param noise Probabilistic noise variance multiplier (default 0.25).
#' @param bins Number of histogram bins (default 10).
#' @param probs Subset of dsBase's fixed probabilities: 0.05, 0.10, 0.25,
#'   0.50, 0.75, 0.90 and 0.95. NULL requests all seven.
#' @return An omop_summary specification.
#' @export
omop_summary <- function(statistic, variable = NULL, levels = NULL, breaks = NULL,
                         lower = NULL, upper = NULL, positive = NULL,
                         reducer = NULL, order_by = NULL,
                         denominator = "all_persons", method = "smallCellsRule",
                         k = 3L, noise = 0.25, bins = 10L, probs = NULL) {
  statistic <- match.arg(statistic, .SUMMARY_STATISTICS)
  if (inherits(breaks, "Date")) breaks <- format(breaks, "%Y-%m-%d")
  if (inherits(breaks, "POSIXt")) breaks <- format(breaks, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  spec <- list(statistic = statistic, variable = variable, levels = levels,
    breaks = breaks, lower = lower, upper = upper, positive = positive,
    reducer = reducer, order_by = order_by,
    denominator = if (statistic == "binary_rate") denominator else NULL,
    method = if (statistic == "numeric_histogram") method else NULL,
    k = if (statistic == "numeric_histogram") k else NULL,
    noise = if (statistic == "numeric_histogram") noise else NULL,
    bins = if (statistic == "numeric_histogram") bins else NULL,
    probs = if (statistic == "quantiles") probs else NULL)
  structure(Filter(Negate(is.null), spec), class = c("omop_summary", "list"))
}

#' Summarize an assigned OMOP table
#'
#' Use recipe_execute() or ds.omop.plan.execute() to prepare the table. The
#' server applies distinct-person support, small-cell suppression and distribution
#' floors. Suppressed groups stay unavailable in combined results. Numeric
#' histograms without public breaks use dsBase's two-pass method to establish
#' common boundaries before combining the released bins.
#' @param x Shared server symbol of an assigned OMOP table.
#' @param summary Specification made by omop_summary().
#' @param datasources Named DataSHIELD connections.
#' @param type Result view: both, split or combine.
#' @return A dsomop_result of per-site and compatible combined summaries.
#' @export
ds.omop.table.summary <- function(x, summary, datasources = NULL, type = "both") {
  if (!is.character(x) || length(x) != 1L || is.na(x) ||
      !grepl("^[A-Za-z][A-Za-z0-9._]*$", x)) stop("x must name a server table.", call. = FALSE)
  if (!inherits(summary, "omop_summary")) stop("Use omop_summary().", call. = FALSE)
  type <- match.arg(type, c("both", "split", "combine"))
  datasources <- .resolve_datasources(datasources)
  aggregate_spec <- function(spec) {
    payload <- .ds_encode_lossless(unclass(spec))
    expr <- as.call(list(as.name("omopTableSummaryDS"), as.name(x), as.character(payload)))
    .ds_safe_aggregate(datasources, expr = expr)
  }
  warnings <- character()
  range_missing <- character()
  request <- summary
  if (type != "split" && summary$statistic == "numeric_histogram" &&
      is.null(summary$breaks) && !identical(summary$reducer, "records")) {
    first <- summary
    first$phase <- "range"
    ranges <- aggregate_spec(first)
    valid <- vapply(ranges, function(d) is.data.frame(d) && nrow(d) == 1L &&
      all(c("lower", "upper") %in% names(d)) &&
      is.finite(d$lower) && is.finite(d$upper) && d$lower < d$upper, logical(1))
    range_missing <- setdiff(names(datasources), names(ranges)[valid])
    if (!length(range_missing)) {
      request$shared_range <- c(min(vapply(ranges, `[[`, numeric(1), "lower")),
        max(vapply(ranges, `[[`, numeric(1), "upper")))
    } else warnings <- paste0("Pooled histogram unavailable: no usable range from site(s) ",
      paste(range_missing, collapse = ", "), ".")
  }
  raw <- aggregate_spec(request)
  raw <- .analysis_complete_results(raw, names(datasources), "Typed summary")
  combined <- NULL
  if (type != "split" && !length(range_missing)) {
    # Align exact keys and schemas: a missing cell at any site stays absent.
    columns <- lapply(raw, names)
    if (any(vapply(raw, nrow, integer(1)) == 0L)) {
      warnings <- "Pooled result unavailable: a centre suppressed or returned no rows."
    } else if (!all(vapply(columns, identical, logical(1), columns[[1L]]))) {
      warnings <- "Sites returned incompatible summary schemas."
    } else if (summary$statistic == "numeric_histogram" &&
        !all(vapply(raw, function(d) identical(d[c("bin_start", "bin_end")],
          raw[[1L]][c("bin_start", "bin_end")]), logical(1)))) {
      warnings <- "Pooled histogram unavailable: centres released different bin boundaries. Use common public breaks."
    } else if (summary$statistic == "distinct") {
      warnings <- "Distinct counts are site-local; arithmetic pooling is unavailable."
    } else {
      frames <- raw
      keys <- if ("level" %in% columns[[1L]]) Reduce(intersect, lapply(raw, `[[`, "level")) else NULL
      if (!is.null(keys)) frames <- lapply(raw, function(d) d[match(keys, d$level), , drop = FALSE])
      if (all(vapply(frames, nrow, integer(1)) > 0L) &&
          all(vapply(frames, nrow, integer(1)) == nrow(frames[[1L]]))) {
        combined <- frames[[1L]]
        for (n in intersect(c("count", "n_persons", "numerator", "denominator"), names(combined)))
          combined[[n]] <- Reduce(`+`, lapply(frames, `[[`, n))
        if (summary$statistic == "quantiles") {
          if (!all(vapply(frames, function(d) identical(d$probability, frames[[1L]]$probability), logical(1))))
            stop("Incompatible quantile probabilities.", call. = FALSE)
          combined$value <- Reduce(`+`, lapply(frames, function(d) d$count * d$value)) / combined$count
          warnings <- c(warnings, "Pooled quantiles use the ds.quantileMean weighted approximation.")
        }
        if (summary$statistic == "range") {
          combined$minimum <- min(vapply(frames, function(d) d$minimum, numeric(1)))
          combined$maximum <- max(vapply(frames, function(d) d$maximum, numeric(1)))
        }
        if ("mean" %in% names(combined)) {
          n <- lapply(frames, `[[`, "count")
          means <- lapply(frames, `[[`, "mean")
          total <- Reduce(`+`, n)
          mu <- Reduce(`+`, Map(`*`, n, means)) / total
          combined$mean <- mu
          combined$sd <- sqrt(Reduce(`+`, Map(function(d, w, m)
            (w - 1) * d$sd^2 + w * (m - mu)^2, frames, n, means)) / (total - 1))
        }
        if ("rate" %in% names(combined)) combined$rate <- combined$numerator / combined$denominator
      }
    }
  }
  if (type != "split" && is.null(combined)) {
    absent <- names(raw)[vapply(raw, function(d) !nrow(d), logical(1))]
    if (length(absent)) warnings <- c(warnings, paste0("Pooled result unavailable: site(s) ",
      paste(absent, collapse = ", "), " suppressed or returned no rows."))
  }
  result <- dsomop_result(per_site = raw, pooled = combined,
    meta = list(type = type, servers = names(raw), warnings = warnings))
  .result_type_view(result, type, combine_reason = if (length(warnings)) warnings[[1L]] else NULL)
}
