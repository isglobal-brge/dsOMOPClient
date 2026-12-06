# Module: Result Pooling
# Functions for pooling per-site results into combined summaries.

# Empty release frames can represent absence or threshold suppression. Never
# infer which occurred, or ask the server to distinguish them.
.pool_frame_problem <- function(frame, label, server) {
  if (is.data.frame(frame) && nrow(frame) == 0L) {
    return(paste0("No released ", label, " from server ", server,
      ": rows are absent or suppressed below the disclosure threshold."))
  }
  paste0("invalid ", label, " from server ", server)
}

.pool_numeric_values <- function(x) {
  vapply(as.list(x), function(value) {
    if (length(value) == 1L) as.numeric(value) else NA_real_
  }, numeric(1))
}

#' Pool counts by summing across servers
#' @param per_site_counts Named numeric vector or list of counts
#' @param policy Character; "strict" or "pooled_only_ok"
#' @return List with $result and $warnings
#' @keywords internal
.pool_counts <- function(per_site_counts, policy = "strict") {
  policy <- match.arg(policy, c("strict", "pooled_only_ok"))
  vals <- .pool_numeric_values(per_site_counts)
  warnings <- character(0)

  has_na <- is.na(vals)
  if (any(has_na)) {
    bad <- names(vals)[has_na]
    if (policy == "strict") {
      return(list(
        result = NULL,
        warnings = paste0("Strict pooling failed: suppressed or unavailable (NA) counts from server(s) ",
                          paste(bad, collapse = ", "))
      ))
    }
    warnings <- paste0("Dropped server(s) with NA counts: ",
                       paste(bad, collapse = ", "))
    vals <- vals[!has_na]
  }

  if (length(vals) == 0) {
    return(list(result = NULL, warnings = c(warnings, "No valid counts to pool")))
  }

  list(result = sum(vals), warnings = warnings)
}

#' Pool means weighted by count
#' @param per_site_means Named numeric vector of means
#' @param per_site_counts Named numeric vector of counts (same names)
#' @param policy Character; pooling policy
#' @return List with $result and $warnings
#' @keywords internal
.pool_means <- function(per_site_means, per_site_counts, policy = "strict") {
  policy <- match.arg(policy, c("strict", "pooled_only_ok"))
  means <- .pool_numeric_values(per_site_means)
  counts <- .pool_numeric_values(per_site_counts)
  warnings <- character(0)

  # Align every named contributor; an absent component is unknown.
  common <- union(names(means), names(counts))
  means <- means[common]
  counts <- counts[common]

  invalid <- is.na(means) | is.na(counts)
  if (any(invalid)) {
    bad <- common[invalid]
    if (policy == "strict") {
      return(list(
        result = NULL,
        warnings = paste0("Strict pooling failed: suppressed, unavailable or invalid mean/count from server(s) ",
                          paste(bad, collapse = ", "))
      ))
    }
    warnings <- paste0("Dropped server(s): ", paste(bad, collapse = ", "))
    means <- means[!invalid]
    counts <- counts[!invalid]
  }

  if (length(means) == 0 || sum(counts) == 0) {
    return(list(result = NULL, warnings = c(warnings, "No valid data to pool means")))
  }

  list(result = sum(counts * means) / sum(counts), warnings = warnings)
}

#' Pool variance using Cochrane formula
#' @param per_site_var Named numeric vector of variances
#' @param per_site_means Named numeric vector of means
#' @param per_site_counts Named numeric vector of counts
#' @param policy Character; pooling policy
#' @return List with $result and $warnings
#' @keywords internal
.pool_variance <- function(per_site_var, per_site_means, per_site_counts,
                           policy = "strict") {
  policy <- match.arg(policy, c("strict", "pooled_only_ok"))
  vars <- .pool_numeric_values(per_site_var)
  means <- .pool_numeric_values(per_site_means)
  counts <- .pool_numeric_values(per_site_counts)
  warnings <- character(0)

  common <- Reduce(union, list(names(vars), names(means), names(counts)))
  vars <- vars[common]
  means <- means[common]
  counts <- counts[common]

  invalid <- is.na(vars) | is.na(means) | is.na(counts)
  if (any(invalid)) {
    bad <- common[invalid]
    if (policy == "strict") {
      return(list(
        result = NULL,
        warnings = paste0("Strict pooling failed: suppressed, unavailable or invalid data from server(s) ",
                          paste(bad, collapse = ", "))
      ))
    }
    warnings <- paste0("Dropped server(s): ", paste(bad, collapse = ", "))
    vars <- vars[!invalid]
    means <- means[!invalid]
    counts <- counts[!invalid]
  }

  N <- sum(counts)
  if (length(vars) == 0 || N <= 1) {
    return(list(result = NULL, warnings = c(warnings, "Insufficient data for pooled variance")))
  }

  pooled_mean <- sum(counts * means) / N
  within_ss <- sum((counts - 1) * vars)
  between_ss <- sum(counts * (means - pooled_mean)^2)
  pooled_var <- (within_ss + between_ss) / (N - 1)

  list(result = pooled_var, warnings = warnings)
}

#' Inverse-variance meta-analysis of per-site log-effect estimates
#'
#' The cross-database EVIDENCE SYNTHESIS half that the server cannot do
#' single-site: pool each site's per-site effect estimate (a log hazard/rate
#' ratio from \code{dsomop:cm.effect_estimate}, or a log IRR from
#' \code{dsomop:sccs.incidence_rate_ratio}) into ONE pooled estimate + 95\% CI
#' by inverse-variance weighting — the \code{metafor::rma} pattern done by hand
#' (no new dependency). Both a FIXED-effect and a random-effects
#' (DerSimonian-Laird) pool are returned, plus Cochran's Q, \eqn{I^2}, and
#' \eqn{\tau^2}.
#'
#' No patient data crosses sites: the inputs are the already disclosure-safe
#' per-site \code{log_estimate} + \code{se_log_estimate} (the inverse-variance
#' sufficient statistics). A site whose per-site estimate was SUPPRESSED (NA /
#' small arm, the server fail-closed) is simply ABSENT from the pool — exactly
#' the \code{pooled_only_ok} behaviour of \code{\link{.pool_variance}}; under
#' \code{strict} any NA site aborts the pool fail-closed.
#'
#' @param per_site_logest Named numeric vector of per-site log-effect estimates.
#' @param per_site_se Named numeric vector of per-site SEs of the log-estimate
#'   (same names).
#' @param policy Character; \code{"strict"} (any NA site aborts) or
#'   \code{"pooled_only_ok"} (drop NA sites, pool the rest).
#' @return List with \code{$result} (a one-row data.frame: pooled HR/RR + CI
#'   under both models, plus \code{n_databases}, \code{q}, \code{i2}, \code{tau2})
#'   and \code{$warnings}.
#' @keywords internal
.pool_effect_estimate <- function(per_site_logest, per_site_se,
                                  policy = "strict") {
  policy <- match.arg(policy, c("strict", "pooled_only_ok"))
  logest <- .pool_numeric_values(per_site_logest)
  se <- .pool_numeric_values(per_site_se)
  warnings <- character(0)

  common <- union(names(logest), names(se))
  logest <- logest[common]
  se <- se[common]

  # A site is usable only with a finite estimate AND a finite, strictly positive
  # SE (se <= 0 is degenerate; the server NAs both together, but guard anyway).
  invalid <- is.na(logest) | is.na(se) | !is.finite(logest) | !is.finite(se) |
    se <= 0
  if (any(invalid)) {
    bad <- common[invalid]
    if (policy == "strict") {
      return(list(
        result = NULL,
        warnings = paste0("Strict pooling failed: suppressed/invalid per-site ",
                          "effect estimate from server(s) ",
                          paste(bad, collapse = ", "))
      ))
    }
    warnings <- paste0("Dropped server(s) with suppressed per-site estimate: ",
                       paste(bad, collapse = ", "))
    logest <- logest[!invalid]
    se <- se[!invalid]
  }

  k <- length(logest)
  if (k == 0) {
    return(list(result = NULL,
                warnings = c(warnings, "No valid per-site estimates to pool")))
  }

  # --- Fixed-effect inverse-variance pool ---
  w <- 1 / se^2
  fe_logest <- sum(w * logest) / sum(w)
  fe_se <- sqrt(1 / sum(w))

  # --- Heterogeneity (Cochran's Q, I^2, DerSimonian-Laird tau^2) ---
  q <- sum(w * (logest - fe_logest)^2)
  df <- k - 1
  i2 <- if (df > 0 && q > 0) max(0, (q - df) / q) * 100 else 0
  c_dl <- sum(w) - sum(w^2) / sum(w)
  tau2 <- if (df > 0 && c_dl > 0) max(0, (q - df) / c_dl) else 0

  # --- Random-effects pool (inverse of within + between variance) ---
  w_re <- 1 / (se^2 + tau2)
  re_logest <- sum(w_re * logest) / sum(w_re)
  re_se <- sqrt(1 / sum(w_re))

  z <- stats::qnorm(0.975)
  result <- data.frame(
    n_databases       = k,
    estimate_fixed    = exp(fe_logest),
    ci_lo_fixed       = exp(fe_logest - z * fe_se),
    ci_hi_fixed       = exp(fe_logest + z * fe_se),
    estimate_random   = exp(re_logest),
    ci_lo_random      = exp(re_logest - z * re_se),
    ci_hi_random      = exp(re_logest + z * re_se),
    log_estimate_fixed = fe_logest,
    se_log_estimate_fixed = fe_se,
    q                 = q,
    i2                = i2,
    tau2              = tau2,
    stringsAsFactors  = FALSE)

  if (k == 1) {
    warnings <- c(warnings,
                  "Only one site contributed; pooled estimate == that site's.")
  }
  list(result = result, warnings = warnings)
}

#' Pool proportions weighted by denominator
#' @param per_site_num Named numeric vector of numerators
#' @param per_site_denom Named numeric vector of denominators
#' @param policy Character; pooling policy
#' @return List with $result and $warnings
#' @keywords internal
.pool_proportions <- function(per_site_num, per_site_denom, policy = "strict") {
  policy <- match.arg(policy, c("strict", "pooled_only_ok"))
  nums <- .pool_numeric_values(per_site_num)
  denoms <- .pool_numeric_values(per_site_denom)
  warnings <- character(0)

  common <- union(names(nums), names(denoms))
  nums <- nums[common]
  denoms <- denoms[common]

  invalid <- is.na(nums) | is.na(denoms)
  if (any(invalid)) {
    bad <- common[invalid]
    if (policy == "strict") {
      return(list(
        result = NULL,
        warnings = paste0("Strict pooling failed: suppressed, unavailable or invalid data from server(s) ",
                          paste(bad, collapse = ", "))
      ))
    }
    warnings <- paste0("Dropped server(s): ", paste(bad, collapse = ", "))
    nums <- nums[!invalid]
    denoms <- denoms[!invalid]
  }

  if (length(nums) == 0 || sum(denoms) == 0) {
    return(list(result = NULL, warnings = c(warnings, "No valid data to pool proportions")))
  }

  list(result = sum(nums) / sum(denoms), warnings = warnings)
}

#' Pool histograms by bin-wise sum
#'
#' Bins are matched by their edges (\code{bin_start}, \code{bin_end}), the
#' way date counts are matched by period: servers drop suppressed bins, so
#' positions differ between sites. A bin absent or suppressed on a server is
#' unknown there, never zero. Servers whose bins overlap other servers' bins
#' without matching them use different edges and cannot be pooled.
#' @param per_site_histograms Named list of histogram data frames
#'   (each with bin_start, bin_end, count, suppressed)
#' @param policy Character; pooling policy
#' @return List with $result (data.frame) and $warnings
#' @keywords internal
.pool_histograms <- function(per_site_histograms, policy = "strict") {
  policy <- match.arg(policy, c("strict", "pooled_only_ok"))
  warnings <- character(0)

  # Filter valid histograms
  valid <- list()
  for (srv in names(per_site_histograms)) {
    df <- per_site_histograms[[srv]]
    if (is.data.frame(df) && nrow(df) > 0 &&
        all(c("bin_start", "bin_end", "count") %in% names(df))) {
      valid[[srv]] <- df
    } else {
      if (policy == "strict") {
        return(list(
          result = NULL,
          warnings = paste0("Strict pooling failed: ", .pool_frame_problem(df, "histogram", srv))
        ))
      }
      warnings <- c(warnings, paste0("Dropped server: ", .pool_frame_problem(df, "histogram", srv)))
    }
  }

  if (length(valid) == 0) {
    return(list(result = NULL, warnings = c(warnings, "No valid histograms to pool")))
  }

  tolerance <- function(a, b) 1e-6 * pmax(1, abs(a), abs(b))
  same <- function(a, b) abs(a - b) < tolerance(a, b)
  grid_start <- numeric(0)
  grid_end <- numeric(0)
  accepted <- list()
  for (srv in names(valid)) {
    df <- valid[[srv]]
    starts <- suppressWarnings(as.numeric(df$bin_start))
    ends <- suppressWarnings(as.numeric(df$bin_end))
    ok <- all(is.finite(starts) & is.finite(ends) & ends >= starts)
    new_start <- numeric(0)
    new_end <- numeric(0)
    if (ok) {
      for (j in seq_along(starts)) {
        matched <- same(grid_start, starts[[j]]) & same(grid_end, ends[[j]])
        if (any(matched)) next
        cand_start <- c(grid_start, new_start)
        cand_end <- c(grid_end, new_end)
        overlaps <- starts[[j]] < cand_end - tolerance(cand_end, starts[[j]]) &
          ends[[j]] > cand_start + tolerance(cand_start, ends[[j]])
        if (any(overlaps)) {
          ok <- FALSE
          break
        }
        new_start <- c(new_start, starts[[j]])
        new_end <- c(new_end, ends[[j]])
      }
    }
    if (!ok) {
      if (policy == "strict") {
        return(list(
          result = NULL,
          warnings = paste0("Strict pooling failed: mismatched bin edges from server ", srv)
        ))
      }
      warnings <- c(warnings, paste0("Skipped server with mismatched bin edges: ", srv))
      next
    }
    grid_start <- c(grid_start, new_start)
    grid_end <- c(grid_end, new_end)
    accepted[[srv]] <- df
  }

  ordering <- order(grid_start, grid_end)
  grid_start <- grid_start[ordering]
  grid_end <- grid_end[ordering]
  counts <- vapply(accepted, function(df) {
    starts <- as.numeric(df$bin_start)
    ends <- as.numeric(df$bin_end)
    values <- suppressWarnings(as.numeric(df$count))
    if ("suppressed" %in% names(df)) values[df$suppressed %in% TRUE] <- NA_real_
    vapply(seq_along(grid_start), function(i) {
      at <- which(same(starts, grid_start[[i]]) & same(ends, grid_end[[i]]))
      if (length(at) == 1L) values[[at]] else NA_real_
    }, numeric(1L))
  }, numeric(length(grid_start)))
  if (is.null(dim(counts))) {
    counts <- matrix(counts, nrow = length(grid_start))
  }
  known <- !is.na(counts)
  suppressed <- rowSums(known) < ncol(counts)
  pooled <- data.frame(
    bin_start = grid_start,
    bin_end = grid_end,
    count = rowSums(counts, na.rm = TRUE),
    suppressed = suppressed,
    stringsAsFactors = FALSE
  )

  # A suppressed site contribution is unknown, not zero.  Under the default
  # strict policy the corresponding pooled cell must therefore remain unknown;
  # otherwise pooled - visible sites would reveal the suppressed contribution.
  if (identical(policy, "strict")) {
    pooled$count[pooled$suppressed] <- NA_real_
  } else if (any(pooled$suppressed)) {
    warnings <- c(
      warnings,
      "Some histogram bins omit suppressed site contributions."
    )
  }

  list(result = pooled, warnings = warnings)
}

# Public concept counts retain decimal ID identity across database encodings.
# Other categories (for example text code "01") must retain their exact keys.
.canonical_concept_frames <- function(frames, columns) {
  attrs <- attributes(frames)
  out <- lapply(frames, function(frame) {
    if (!is.data.frame(frame)) return(frame)
    for (column in intersect(columns, names(frame))) {
      if (column == "value" || is.character(frame[[column]]) || is.factor(frame[[column]])) {
        raw <- frame[[column]]
        keys <- .conceptIdKey(raw)
        # Older servers return raw value strings. Preserve their distinction
        # before canonicalization; current servers already label collisions.
        if (column == "value" && anyDuplicated(keys) &&
            any(as.character(raw) != keys, na.rm = TRUE)) {
          labels <- frame$concept_name %||% keys
          duplicate <- duplicated(keys) | duplicated(keys, fromLast = TRUE)
          labels[duplicate] <- paste0(labels[duplicate], " [", as.character(raw)[duplicate], "]")
          frame$concept_name <- labels
        }
        frame[[column]] <- keys
      }
    }
    frame
  })
  attributes(out) <- attrs
  out
}

#' Pool top-K concept results using two-pass merge
#'
#' Rows are matched by \code{key_cols}. The ranking metric and every other
#' additive count column in \code{sum_cols} are summed; a key must be released
#' by every server (its absence or suppression anywhere drops it, so a rare
#' key is never surfaced). A count suppressed on a server leaves that pooled
#' count \code{NA}. Labels such as \code{concept_name} are carried from the
#' first server that has them.
#' @param per_site_dfs Named list of data frames with the key columns and a
#'   metric column
#' @param metric_col Character; name of the metric column used for ranking
#' @param k Integer; number of top results to return
#' @param policy Character; pooling policy
#' @param key_cols Character; the columns identifying a row
#'   (default \code{"concept_id"}).
#' @param sum_cols Character; further additive count columns to sum when every
#'   server returns them.
#' @return List with $result (data.frame) and $warnings
#' @keywords internal
.pool_top_k <- function(per_site_dfs, metric_col, k, policy = "strict",
                        key_cols = "concept_id", sum_cols = character(0)) {
  policy <- match.arg(policy, c("strict", "pooled_only_ok"))
  warnings <- character(0)
  per_site_dfs <- .canonical_concept_frames(per_site_dfs,
    grep("(^|_)concept_id$", key_cols, value = TRUE))

  valid <- list()
  for (srv in names(per_site_dfs)) {
    df <- per_site_dfs[[srv]]
    if (is.data.frame(df) && nrow(df) > 0 && all(key_cols %in% names(df)) &&
        metric_col %in% names(df)) {
      valid[[srv]] <- df
    } else {
      if (policy == "strict") {
        return(list(
          result = NULL,
          warnings = paste0("Strict pooling failed: ", .pool_frame_problem(df, "data", srv))
        ))
      }
      warnings <- c(warnings, paste0("Dropped server: ", .pool_frame_problem(df, "data", srv)))
    }
  }

  if (length(valid) == 0) {
    return(list(result = NULL, warnings = c(warnings, "No valid data for top-K pooling")))
  }

  # Keep every released count column. Missing columns remain unknown on that
  # server, so their pooled cells are NA rather than disappearing or using zero.
  sum_cols <- unique(c(metric_col, intersect(
    sum_cols, unique(unlist(lapply(valid, names), use.names = FALSE))
  )))
  incomplete_cols <- sum_cols[vapply(sum_cols, function(column) {
    any(!vapply(valid, function(df) column %in% names(df), logical(1)))
  }, logical(1))]
  if (length(incomplete_cols)) warnings <- c(warnings, paste0(
    "Count columns absent on a server are NA in the pool: ",
    paste(incomplete_cols, collapse = ", "), "."))
  label_cols <- setdiff(
    unique(unlist(lapply(valid, names), use.names = FALSE)),
    c(key_cols, sum_cols)
  )
  label_cols <- intersect(label_cols, c("concept_name", "domain_id",
                                        "vocabulary_id"))

  # Pass 1: union of keys, in first-seen order.
  site_keys <- lapply(valid, .analysis_pooling_key, key_columns = key_cols)
  all_keys <- unique(unlist(site_keys, use.names = FALSE))
  duplicate_keys <- unique(unlist(lapply(site_keys, function(keys) keys[duplicated(keys)]),
                                  use.names = FALSE))
  if (length(duplicate_keys)) {
    warnings <- c(warnings, paste0(
      "Keys duplicated within a server are unavailable in the pool; ",
      "separately released counts have no exact combination rule."))
    all_keys <- setdiff(all_keys, duplicate_keys)
  }
  if (!length(all_keys)) return(list(result = NULL, warnings = warnings))
  key_rows <- lapply(all_keys, function(key) {
    for (srv in names(valid)) {
      at <- match(key, site_keys[[srv]])
      if (!is.na(at)) return(valid[[srv]][at, key_cols, drop = FALSE])
    }
  })
  merged <- do.call(rbind, key_rows)
  rownames(merged) <- NULL

  # Pass 2: sum each additive column; a key must carry a released metric on
  # every server.
  site_values <- function(column) {
    values <- vapply(names(valid), function(srv) {
      at <- match(all_keys, site_keys[[srv]])
      if (!column %in% names(valid[[srv]])) return(rep(NA_real_, length(at)))
      out <- suppressWarnings(as.numeric(valid[[srv]][[column]]))[at]
      out[is.na(at)] <- NA_real_
      out
    }, numeric(length(all_keys)))
    if (is.null(dim(values))) matrix(values, nrow = length(all_keys)) else values
  }
  metric_values <- site_values(metric_col)
  present <- rowSums(!is.na(metric_values)) >= length(valid)
  for (column in sum_cols) {
    values <- if (identical(column, metric_col)) metric_values else
      site_values(column)
    merged[[column]] <- ifelse(rowSums(is.na(values)) > 0L, NA_real_,
                               rowSums(values))
  }
  for (column in label_cols) {
    merged[[column]] <- vapply(all_keys, function(key) {
      for (srv in names(valid)) {
        if (!column %in% names(valid[[srv]])) next
        at <- match(key, site_keys[[srv]])
        if (!is.na(at)) {
          value <- as.character(valid[[srv]][[column]][[at]])
          if (!is.na(value)) return(value)
        }
      }
      NA_character_
    }, character(1L), USE.NAMES = FALSE)
  }

  # Strict pooling: keep ONLY concepts present (above the per-site gate) on every
  # server, summed across them. A concept missing/suppressed on any server is
  # DROPPED entirely -- never surfaced, and no `suppressed` column is built,
  # because a concept's mere appearance would itself reveal it exists with too
  # few people. (Disclosure is enforced server-side; the client never constructs
  # or exposes a suppressed marker.)
  merged <- merged[present, , drop = FALSE]
  merged <- merged[order(-merged[[metric_col]], na.last = TRUE), , drop = FALSE]
  n <- min(nrow(merged), k)
  merged <- merged[seq_len(n), , drop = FALSE]
  # Keep the servers' column order.
  reference <- names(valid[[1L]])
  ordered <- c(intersect(reference, names(merged)),
               setdiff(names(merged), reference))
  merged <- merged[, ordered, drop = FALSE]
  rownames(merged) <- NULL

  list(result = merged, warnings = warnings)
}

# --- Contracted analysis-catalog pooling ------------------------------------
#
# Catalog entries advertise a server-owned pooling contract.  This path is
# intentionally separate from the legacy result-type dispatcher below: a
# catalog result is never combined by guessing semantics from column names.

.analysis_pooling_fail <- function(...) {
  stop("Invalid analysis pooling contract: ", ..., call. = FALSE)
}

.analysis_pooling_scalar_name <- function(x, field, columns) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x) ||
      !x %in% columns) {
    .analysis_pooling_fail("'", field,
                           "' must name one contracted output column.")
  }
  x
}

.analysis_pooling_column_names <- function(x, field, columns) {
  if (!is.character(x) || length(x) == 0L || anyNA(x) || any(!nzchar(x)) ||
      anyDuplicated(x) || !all(x %in% columns)) {
    .analysis_pooling_fail("'", field,
                           "' must name one or more contracted columns.")
  }
  x
}

.validate_analysis_pooling_columns <- function(columns) {
  if (!is.list(columns) || length(columns) == 0L || is.null(names(columns)) ||
      anyNA(names(columns)) || any(!nzchar(names(columns))) ||
      anyDuplicated(names(columns))) {
    .analysis_pooling_fail(
      "'columns' must be a non-empty, uniquely named list."
    )
  }
  roles <- character(length(columns))
  names(roles) <- names(columns)
  for (column in names(columns)) {
    spec <- columns[[column]]
    if (!is.list(spec) || is.null(names(spec)) || anyNA(names(spec)) ||
        any(!nzchar(names(spec))) || anyDuplicated(names(spec))) {
      .analysis_pooling_fail("column '", column,
                             "' must have a uniquely named specification.")
    }
    role <- spec$role
    allowed_roles <- c("key", "label", "sum", "ratio", "weighted_mean",
                       "pooled_sd", "min", "max", "nonpoolable")
    if (!is.character(role) || length(role) != 1L || is.na(role) ||
        !role %in% allowed_roles) {
      .analysis_pooling_fail("column '", column,
                             "' has an unsupported role.")
    }
    allowed_fields <- switch(
      role,
      ratio = c("role", "numerator", "denominator", "scale"),
      weighted_mean = c("role", "weight"),
      pooled_sd = c("role", "mean", "count"),
      nonpoolable = c("role", "reason"),
      "role"
    )
    extra <- setdiff(names(spec), allowed_fields)
    missing <- setdiff(allowed_fields, names(spec))
    if (length(extra) > 0L || length(missing) > 0L) {
      .analysis_pooling_fail("column '", column,
                             "' has fields inconsistent with role '", role,
                             "'.")
    }
    if (identical(role, "nonpoolable") &&
        (!is.character(spec$reason) || length(spec$reason) != 1L ||
         is.na(spec$reason) || !nzchar(spec$reason))) {
      .analysis_pooling_fail("column '", column,
                             "' has an invalid non-poolable reason.")
    }
    roles[[column]] <- role
  }

  for (column in names(columns)) {
    spec <- columns[[column]]
    role <- roles[[column]]
    if (identical(role, "ratio")) {
      numerator <- .analysis_pooling_column_names(
        spec$numerator, paste0(column, "$numerator"), names(columns)
      )
      denominator <- .analysis_pooling_column_names(
        spec$denominator, paste0(column, "$denominator"), names(columns)
      )
      scale <- suppressWarnings(as.numeric(spec$scale))
      if (length(scale) != 1L || is.na(scale) || !is.finite(scale) ||
          scale <= 0 || !all(roles[numerator] == "sum") ||
          !all(roles[denominator] == "sum")) {
        .analysis_pooling_fail("ratio column '", column,
                               "' requires two sum columns and a positive ",
                               "finite scale.")
      }
    } else if (identical(role, "weighted_mean")) {
      weight <- .analysis_pooling_scalar_name(
        spec$weight, paste0(column, "$weight"), names(columns)
      )
      if (!identical(roles[[weight]], "sum")) {
        .analysis_pooling_fail("weighted-mean column '", column,
                               "' must reference a sum column.")
      }
    } else if (identical(role, "pooled_sd")) {
      mean_column <- .analysis_pooling_scalar_name(
        spec$mean, paste0(column, "$mean"), names(columns)
      )
      count_column <- .analysis_pooling_scalar_name(
        spec$count, paste0(column, "$count"), names(columns)
      )
      if (!roles[[mean_column]] %in% c("weighted_mean", "nonpoolable") ||
          !identical(roles[[count_column]], "sum")) {
        .analysis_pooling_fail("pooled-SD column '", column,
                               "' must reference a mean and a sum column.")
      }
    }
  }
  roles
}

#' Validate a server-owned analysis pooling contract
#'
#' @param contract Contract returned by omopAnalysisGetDS().
#' @param per_site Optional named list of returned data frames.  When supplied,
#'   each frame must have exactly the contracted schema, including empty frames.
#' @return The validated contract, invisibly.
#' @keywords internal
.validate_analysis_pooling_contract <- function(contract, per_site = NULL) {
  if (!is.list(contract) || is.null(names(contract)) ||
      anyNA(names(contract)) || any(!nzchar(names(contract))) ||
      anyDuplicated(names(contract))) {
    .analysis_pooling_fail("the contract must be a uniquely named list.")
  }
  version <- suppressWarnings(as.numeric(contract$version))
  if (length(version) != 1L || is.na(version) || !is.finite(version) ||
      version != 1) {
    .analysis_pooling_fail("'version' must be exactly 1.")
  }
  strategy <- contract$strategy
  strategies <- c("tabular", "effect_estimate", "kaplan_meier",
                  "not_poolable", "dqd_network")
  if (!is.character(strategy) || length(strategy) != 1L || is.na(strategy) ||
      !strategy %in% strategies) {
    .analysis_pooling_fail("'strategy' is unsupported.")
  }

  required <- switch(
    strategy,
    tabular = c("version", "strategy", "columns"),
    effect_estimate = c("version", "strategy", "columns", "strata",
                        "log_estimate", "standard_error", "transform"),
    kaplan_meier = c("version", "strategy", "columns", "strata", "order",
                     "at_risk", "events", "survival", "order_start",
                     "order_step"),
    dqd_network = c("version", "strategy"),
    not_poolable = c("version", "strategy", "reason")
  )
  if (!setequal(names(contract), required)) {
    .analysis_pooling_fail("strategy '", strategy,
                           "' has missing or unknown top-level fields.")
  }

  if (identical(strategy, "dqd_network")) return(invisible(contract))
  if (identical(strategy, "not_poolable")) {
    if (!is.character(contract$reason) || length(contract$reason) != 1L ||
        is.na(contract$reason) || !nzchar(contract$reason)) {
      .analysis_pooling_fail("'reason' must be one non-empty string.")
    }
    return(invisible(contract))
  }

  roles <- .validate_analysis_pooling_columns(contract$columns)
  column_names <- names(contract$columns)
  if (identical(strategy, "effect_estimate")) {
    log_column <- .analysis_pooling_scalar_name(
      contract$log_estimate, "log_estimate", column_names
    )
    se_column <- .analysis_pooling_scalar_name(
      contract$standard_error, "standard_error", column_names
    )
    if (identical(log_column, se_column) ||
        any(roles[c(log_column, se_column)] != "nonpoolable") ||
        !identical(contract$transform, "exp")) {
      .analysis_pooling_fail(
        "effect_estimate requires distinct non-poolable estimate/SE columns ",
        "and transform 'exp'."
      )
    }
    strata <- contract$strata
    if (!is.character(strata) || anyNA(strata) || any(!nzchar(strata)) ||
        anyDuplicated(strata) || !all(strata %in% column_names) ||
        !all(roles[strata] == "key")) {
      .analysis_pooling_fail(
        "effect_estimate 'strata' must contain unique key columns."
      )
    }
    if (!setequal(strata, names(roles)[roles == "key"])) {
      .analysis_pooling_fail(
        "effect_estimate 'strata' must include every key column."
      )
    }
  } else if (identical(strategy, "kaplan_meier")) {
    strata <- contract$strata
    if (!is.character(strata) || length(strata) == 0L || anyNA(strata) ||
        any(!nzchar(strata)) ||
        anyDuplicated(strata) || !all(strata %in% column_names)) {
      .analysis_pooling_fail("'strata' must contain unique contracted columns.")
    }
    fields <- c("order", "at_risk", "events", "survival")
    referenced <- vapply(fields, function(field) {
      .analysis_pooling_scalar_name(contract[[field]], field, column_names)
    }, character(1L))
    if (anyDuplicated(c(strata, referenced)) ||
        !all(roles[c(strata, referenced[["order"]])] == "key") ||
        !all(roles[c(referenced[["at_risk"]], referenced[["events"]])] ==
             "sum") ||
        !identical(roles[[referenced[["survival"]]]], "nonpoolable")) {
      .analysis_pooling_fail(
        "Kaplan-Meier strata/order must be keys, risk/events sums, and ",
        "survival non-poolable."
      )
    }
    for (field in c("order_start", "order_step")) {
      value <- suppressWarnings(as.numeric(contract[[field]]))
      if (length(value) != 1L || is.na(value) || !is.finite(value) ||
          (identical(field, "order_step") && value <= 0)) {
        .analysis_pooling_fail("Kaplan-Meier '", field,
                               "' must be finite",
                               if (identical(field, "order_step")) {
                                 " and positive."
                               } else ".")
      }
    }
  }

  if (!is.null(per_site)) {
    if (!is.list(per_site) || length(per_site) == 0L ||
        is.null(names(per_site)) || anyNA(names(per_site)) ||
        any(!nzchar(names(per_site))) || anyDuplicated(names(per_site))) {
      .analysis_pooling_fail("per-site results must be a non-empty named list.")
    }
    bad <- names(per_site)[!vapply(per_site, function(frame) {
      is.data.frame(frame) && identical(names(frame), column_names)
    }, logical(1L))]
    if (length(bad) > 0L) {
      .analysis_pooling_fail("output schema differs on server(s): ",
                             paste(bad, collapse = ", "), ".")
    }
  }
  invisible(contract)
}

.analysis_pooling_contract_uses_counts <- function(contract) {
  if (!is.list(contract) || contract$strategy %in% "not_poolable") {
    return(FALSE)
  }
  roles <- vapply(contract$columns, `[[`, character(1L), "role")
  any(roles %in% c("sum", "ratio", "weighted_mean", "pooled_sd"))
}

.analysis_pooling_key <- function(frame, key_columns) {
  if (nrow(frame) == 0L) return(character(0))
  if (length(key_columns) == 0L) return(rep("__all__", nrow(frame)))
  encoded <- lapply(key_columns, function(column) {
    value <- if (grepl("(^|_)concept_id$", column)) .conceptIdKey(frame[[column]]) else
      as.character(frame[[column]])
    missing <- is.na(value)
    value[missing] <- ""
    paste0(ifelse(missing, "N", "V"), nchar(value, type = "bytes"),
           ":", value)
  })
  do.call(paste, c(encoded, sep = "\034"))
}

.analysis_pooling_numeric <- function(frame, column) {
  value <- suppressWarnings(as.numeric(frame[[column]]))
  if (length(value) != nrow(frame)) rep(NA_real_, nrow(frame)) else value
}

.analysis_pooling_na_like <- function(x, n) {
  if (inherits(x, "Date")) return(as.Date(rep(NA_real_, n), origin = "1970-01-01"))
  if (inherits(x, "POSIXct")) return(as.POSIXct(rep(NA_real_, n), origin = "1970-01-01"))
  if (is.factor(x)) return(factor(rep(NA_character_, n), levels = levels(x)))
  if (is.character(x)) return(rep(NA_character_, n))
  if (is.integer(x)) return(rep(NA_integer_, n))
  if (is.logical(x)) return(rep(NA, n))
  rep(NA_real_, n)
}

.pool_analysis_tabular <- function(per_site, contract,
                                   policy = c("strict", "pooled_only_ok")) {
  policy <- match.arg(policy)
  if (all(vapply(per_site, nrow, integer(1L)) == 0L)) {
    return(list(result = NULL,
                warnings = "No server returned a disclosure-safe result."))
  }
  roles <- vapply(contract$columns, `[[`, character(1L), "role")
  key_columns <- names(roles)[roles == "key"]
  keys <- lapply(per_site, .analysis_pooling_key, key_columns = key_columns)
  duplicates <- names(keys)[vapply(keys, anyDuplicated, integer(1L)) > 0L]
  if (length(duplicates) > 0L) {
    .analysis_pooling_fail("group keys are not unique on server(s): ",
                           paste(duplicates, collapse = ", "), ".")
  }

  groups <- if (identical(policy, "strict")) {
    if (length(keys) == 1L) keys[[1L]] else Reduce(intersect, keys)
  } else {
    unique(unlist(keys, use.names = FALSE))
  }
  incomplete <- any(vapply(keys, function(x) !setequal(x, groups), logical(1L)))
  if (length(groups) == 0L) {
    return(list(
      result = NULL,
      warnings = "No group was present and disclosure-safe on every server."
    ))
  }

  # The first server supplies key values and column classes. Every common key
  # has exactly one row per site (proved above); all arithmetic reads the source
  # frames, never a previously derived pooled column.
  index <- lapply(keys, function(x) match(groups, x))
  source_site <- vapply(seq_along(groups), function(row) {
    which(!vapply(index, function(i) is.na(i[[row]]), logical(1L)))[[1L]]
  }, integer(1L))
  pooled_rows <- lapply(seq_along(groups), function(row) {
    server <- source_site[[row]]
    per_site[[server]][index[[server]][[row]], , drop = FALSE]
  })
  pooled <- do.call(rbind, pooled_rows)
  rownames(pooled) <- NULL
  valid <- rep(TRUE, length(groups))

  source_matrix <- function(column) {
    values <- vapply(seq_along(per_site), function(i) {
      .analysis_pooling_numeric(per_site[[i]], column)[index[[i]]]
    }, numeric(length(groups)))
    if (is.null(dim(values))) matrix(values, nrow = length(groups)) else values
  }

  required <- names(roles)[roles %in% c("sum", "weighted_mean", "pooled_sd", "min", "max")]
  contributors <- matrix(TRUE, nrow = length(groups), ncol = length(per_site),
    dimnames = list(NULL, names(per_site)))
  for (column in required) contributors <- contributors & is.finite(source_matrix(column))
  original_source_matrix <- source_matrix
  source_matrix <- function(column) {
    values <- original_source_matrix(column)
    values[!contributors] <- NA_real_
    values
  }
  coverage <- data.frame(
    pooled_sites = apply(contributors, 1L, function(x) paste(names(per_site)[x], collapse = ", ")),
    suppressed_sites = apply(contributors, 1L, function(x) paste(names(per_site)[!x], collapse = ", ")),
    pooling_status = ifelse(rowSums(contributors) == length(per_site), "complete", "partial"),
    stringsAsFactors = FALSE)

  complete <- function(values, predicate = is.finite) {
    ok <- predicate(values)
    if (identical(policy, "strict")) rowSums(ok) == ncol(values) else
      rowSums(ok) > 0L
  }
  sum_available <- function(values) {
    if (identical(policy, "strict")) return(rowSums(values))
    values[!is.finite(values)] <- NA_real_
    rowSums(values, na.rm = TRUE)
  }

  for (column in names(roles)[roles == "sum"]) {
    values <- source_matrix(column)
    ok <- complete(values)
    pooled[[column]] <- sum_available(values)
    valid <- valid & ok
  }
  for (column in names(roles)[roles == "ratio"]) {
    spec <- contract$columns[[column]]
    total_components <- function(columns) {
      values <- vapply(columns, function(component) {
        suppressWarnings(as.numeric(pooled[[component]]))
      }, numeric(nrow(pooled)))
      if (is.null(dim(values))) rep(sum(values), nrow(pooled)) else
        rowSums(values)
    }
    numerator <- total_components(spec$numerator)
    denominator <- total_components(spec$denominator)
    value <- numerator / denominator * as.numeric(spec$scale)
    # The released ratio is derived afresh from the contracted, pooled
    # sufficient statistics. A site may deliberately suppress its own ratio
    # while still releasing released numerator/denominator components; requiring
    # that redundant site-local value would unnecessarily discard a safe pool.
    ok <- is.finite(numerator) & numerator >= 0 & is.finite(denominator) &
      denominator > 0 & is.finite(value)
    pooled[[column]] <- value
    valid <- valid & ok
  }
  for (column in names(roles)[roles == "weighted_mean"]) {
    spec <- contract$columns[[column]]
    values <- source_matrix(column)
    weights <- source_matrix(spec$weight)
    usable <- is.finite(values) & is.finite(weights) & weights > 0
    weighted_values <- values * weights
    weighted_values[!usable] <- 0
    eligible_weights <- weights
    eligible_weights[!usable] <- 0
    total_weight <- rowSums(eligible_weights)
    value <- rowSums(weighted_values) / total_weight
    ok <- if (identical(policy, "strict")) {
      rowSums(usable) == ncol(usable)
    } else rowSums(usable) > 0L
    ok <- ok &
      is.finite(total_weight) & total_weight > 0 & is.finite(value)
    pooled[[column]] <- value
    valid <- valid & ok
  }
  for (column in names(roles)[roles == "pooled_sd"]) {
    spec <- contract$columns[[column]]
    sds <- source_matrix(column)
    means <- source_matrix(spec$mean)
    counts <- source_matrix(spec$count)
    usable <- is.finite(sds) & sds >= 0 & is.finite(means) &
      is.finite(counts) & counts >= 1
    sds[!usable] <- 0
    means[!usable] <- 0
    counts[!usable] <- 0
    total_count <- rowSums(counts)
    pooled_mean <- rowSums(means * counts) / total_count
    within <- rowSums((counts - (counts > 0)) * sds^2)
    between <- rowSums(counts * (means - pooled_mean)^2)
    value <- sqrt(pmax(0, (within + between) / (total_count - 1)))
    ok <- if (identical(policy, "strict")) {
      rowSums(usable) == ncol(usable)
    } else rowSums(usable) > 0L
    ok <- ok &
      is.finite(total_count) & total_count > 1 & is.finite(value)
    pooled[[column]] <- value
    valid <- valid & ok
  }
  for (role in c("min", "max")) {
    for (column in names(roles)[roles == role]) {
      values <- source_matrix(column)
      ok <- complete(values)
      values[!is.finite(values)] <- NA_real_
      pooled[[column]] <- apply(values, 1L,
        if (role == "min") min else max, na.rm = TRUE)
      valid <- valid & ok
    }
  }
  label_conflicts <- character(0)
  for (column in names(roles)[roles == "label"]) {
    output <- pooled[[column]]
    if (is.factor(output)) output <- as.character(output)
    for (row in seq_along(groups)) {
      values <- lapply(seq_along(per_site), function(i) {
        at <- index[[i]][[row]]
        if (is.na(at)) return(NULL)
        value <- per_site[[i]][[column]][[at]]
        if (length(value) != 1L || is.na(value)) NULL else value
      })
      values <- Filter(Negate(is.null), values)
      if (length(values) == 0L) {
        output[[row]] <- NA
      } else if (all(vapply(values, identical, logical(1L), values[[1L]]))) {
        output[[row]] <- values[[1L]]
      } else {
        output[[row]] <- NA
        label_conflicts <- c(label_conflicts, column)
      }
    }
    pooled[[column]] <- output
  }
  nonpoolable <- names(roles)[roles == "nonpoolable"]
  for (column in nonpoolable) {
    pooled[[column]] <- .analysis_pooling_na_like(pooled[[column]], nrow(pooled))
  }

  pooled <- pooled[valid, names(contract$columns), drop = FALSE]
  if (any(coverage$pooling_status == "partial")) {
    pooled <- cbind(pooled, coverage[valid, , drop = FALSE])
  }
  rownames(pooled) <- NULL
  quantile_columns <- names(roles)[roles == "weighted_mean" &
    grepl("^(p05|p10|p25|p50|p75|p90|p95|median)(_|$)", names(roles))]
  warnings <- if (length(quantile_columns))
    "Pooled quantiles use the ds.quantileMean weighted approximation." else character(0)
  if (incomplete) {
    warnings <- c(warnings, if (identical(policy, "strict")) {
      "Groups absent or suppressed on at least one server were omitted."
    } else {
      "Some groups were pooled only over servers that returned them."
    })
  }
  if (any(!valid)) {
    warnings <- c(warnings,
      "Groups with suppressed or invalid sufficient statistics were omitted.")
  }
  if (length(nonpoolable) > 0L) {
    warnings <- c(warnings, paste0(
      "Non-poolable columns were retained as NA: ",
      paste(nonpoolable, collapse = ", "), "."
    ))
  }
  if (length(label_conflicts) > 0L) {
    warnings <- c(warnings, paste0(
      "Conflicting presentation labels were retained as NA: ",
      paste(unique(label_conflicts), collapse = ", "), "."
    ))
  }
  if (nrow(pooled) == 0L) {
    return(list(result = NULL, warnings = unique(c(
      warnings, "No disclosure-safe complete group remained to pool."
    ))))
  }
  list(result = pooled, warnings = unique(warnings))
}

.pool_analysis_effect <- function(per_site, contract,
                                  policy = c("strict", "pooled_only_ok")) {
  policy <- match.arg(policy)
  # Counts and fitted effects must use the same centres. Without a shared
  # per-stratum fit-admission certificate, an incomplete model stays unavailable.
  policy <- "strict"
  substrate <- .pool_analysis_tabular(per_site, contract, policy = policy)
  if (is.null(substrate$result)) return(substrate)

  strata_columns <- contract$strata
  site_keys <- lapply(per_site, .analysis_pooling_key,
                      key_columns = strata_columns)
  groups <- if (identical(policy, "strict")) {
    if (length(site_keys) == 1L) unique(site_keys[[1L]]) else
      Reduce(intersect, lapply(site_keys, unique))
  } else unique(unlist(site_keys, use.names = FALSE))
  if (length(groups) == 0L && length(strata_columns) == 0L) groups <- "__all__"

  one_site <- function(frame, keys, group) {
    rows <- if (length(strata_columns) == 0L) seq_len(nrow(frame)) else
      which(keys == group)
    frame <- frame[rows, , drop = FALSE]
    log_value <- .analysis_pooling_numeric(frame, contract$log_estimate)
    se_value <- .analysis_pooling_numeric(frame, contract$standard_error)
    ok <- is.finite(log_value) & is.finite(se_value) & se_value > 0
    pairs <- unique(data.frame(log_value = log_value[ok], se_value = se_value[ok]))
    if (nrow(pairs) != 1L) return(c(log_value = NA_real_, se_value = NA_real_))
    unlist(pairs[1L, , drop = TRUE], use.names = TRUE)
  }
  pooled_rows <- list()
  warnings <- substrate$warnings %||% character(0)
  for (group in groups) {
    pairs <- lapply(seq_along(per_site), function(i) {
      one_site(per_site[[i]], site_keys[[i]], group)
    })
    log_values <- vapply(pairs, `[[`, numeric(1L), "log_value")
    se_values <- vapply(pairs, `[[`, numeric(1L), "se_value")
    names(log_values) <- names(per_site)
    names(se_values) <- names(per_site)
    pooled <- .pool_effect_estimate(log_values, se_values, policy = policy)
    warnings <- c(warnings, pooled$warnings)
    if (is.null(pooled$result)) next

    if (length(strata_columns) > 0L) {
      source <- which(vapply(site_keys, function(keys) group %in% keys,
                             logical(1L)))[[1L]]
      source_row <- match(group, site_keys[[source]])
      strata <- per_site[[source]][source_row, strata_columns, drop = FALSE]
      pooled$result <- cbind(strata, pooled$result)
    }
    pooled_rows[[length(pooled_rows) + 1L]] <- pooled$result
  }
  if (length(pooled_rows) == 0L) {
    return(list(result = NULL, warnings = unique(c(
      warnings, "No disclosure-safe effect-estimate stratum remained to pool."
    ))))
  }
  estimates <- do.call(rbind, pooled_rows)
  if (length(strata_columns) == 0L) {
    result <- cbind(substrate$result, estimates)
  } else {
    substrate$result$.pool_order <- seq_len(nrow(substrate$result))
    result <- merge(substrate$result, estimates, by = strata_columns,
                    all = FALSE, sort = FALSE)
    result <- result[order(result$.pool_order), , drop = FALSE]
    result$.pool_order <- NULL
  }
  rownames(result) <- NULL
  list(result = result, warnings = unique(warnings))
}

.pool_analysis_kaplan_meier <- function(per_site, contract,
                                        policy = c("strict",
                                                   "pooled_only_ok")) {
  policy <- match.arg(policy)
  # A survival value is a recurrence over every preceding risk set. Allowing a
  # site to disappear for one bin and reappear later would produce no coherent
  # pooled estimand, so KM always uses complete-bin pooling even when the caller
  # permits partial pooling for ordinary independent rows.
  pooled <- .pool_analysis_tabular(per_site, contract, policy = "strict")
  if (is.null(pooled$result)) return(pooled)

  frame <- pooled$result
  strata_columns <- contract$strata
  strata_key <- .analysis_pooling_key(frame, strata_columns)
  order_value <- suppressWarnings(as.numeric(frame[[contract$order]]))
  keep <- is.finite(order_value)
  survival <- rep(NA_real_, nrow(frame))
  warnings <- setdiff(
    pooled$warnings,
    paste0("Non-poolable columns were retained as NA: ",
           contract$survival, ".")
  )
  if (identical(policy, "pooled_only_ok")) {
    warnings <- c(warnings,
      "Kaplan-Meier pooling still requires every preceding risk-set bin from every server; pooled_only_ok cannot skip bins in a survival recurrence.")
  }

  # If a time bin was absent/suppressed anywhere, the common table omits it.
  # Truncate that curve at the first omitted bin instead of silently multiplying
  # across a gap.
  source_orders <- list()
  invalid_order_strata <- character(0)
  for (site in per_site) {
    if (!is.data.frame(site) || nrow(site) == 0L ||
        !all(c(strata_columns, contract$order) %in% names(site))) next
    site_strata <- .analysis_pooling_key(site, strata_columns)
    site_order <- suppressWarnings(as.numeric(site[[contract$order]]))
    invalid_order_strata <- union(
      invalid_order_strata, site_strata[!is.finite(site_order)]
    )
    for (key in unique(site_strata)) {
      source_orders[[key]] <- unique(c(
        source_orders[[key]] %||% numeric(0),
        site_order[site_strata == key & is.finite(site_order)]
      ))
    }
  }
  truncated_for_gap <- FALSE
  if (length(invalid_order_strata) > 0L) {
    keep[strata_key %in% invalid_order_strata] <- FALSE
    warnings <- c(warnings,
      "A Kaplan-Meier curve with an invalid order value was omitted.")
  }
  for (key in names(source_orders)) {
    pooled_orders <- order_value[strata_key == key & is.finite(order_value)]
    omitted <- setdiff(source_orders[[key]], pooled_orders)
    if (length(omitted) > 0L) {
      cutoff <- min(omitted)
      keep[strata_key == key & order_value >= cutoff] <- FALSE
      truncated_for_gap <- TRUE
    }
  }
  if (truncated_for_gap) {
    warnings <- c(warnings,
      "A Kaplan-Meier curve was truncated before its first missing or suppressed time bin.")
  }

  # The contract declares the public sequential grid. This also catches a bin
  # suppressed on every server: such a bin is absent from the union above, but
  # survival must still stop before the gap rather than skip over it.
  grid_truncated <- FALSE
  grid_start <- as.numeric(contract$order_start)
  grid_step <- as.numeric(contract$order_step)
  for (stratum in unique(strata_key)) {
    rows <- which(strata_key == stratum & keep)
    if (length(rows) == 0L) next
    rows <- rows[order(order_value[rows])]
    expected <- grid_start + (seq_along(rows) - 1L) * grid_step
    tolerance <- sqrt(.Machine$double.eps) * pmax(1, abs(expected))
    mismatch <- which(abs(order_value[rows] - expected) > tolerance)
    if (length(mismatch) > 0L) {
      first_bad <- mismatch[[1L]]
      keep[rows[seq.int(first_bad, length(rows))]] <- FALSE
      grid_truncated <- TRUE
    }
  }
  if (grid_truncated) {
    warnings <- c(warnings,
      "A Kaplan-Meier curve was truncated before a missing contracted time bin.")
  }

  for (stratum in unique(strata_key)) {
    rows <- which(strata_key == stratum & keep)
    if (length(rows) == 0L) next
    rows <- rows[order(order_value[rows])]
    if (anyDuplicated(order_value[rows])) {
      .analysis_pooling_fail(
        "Kaplan-Meier order values are not unique within a stratum."
      )
    }
    risk <- suppressWarnings(as.numeric(frame[[contract$at_risk]][rows]))
    events <- suppressWarnings(as.numeric(frame[[contract$events]][rows]))
    valid <- is.finite(risk) & risk > 0 & is.finite(events) & events >= 0 &
      events <= risk
    if (!all(valid)) {
      first_bad <- which(!valid)[[1L]]
      keep[rows[seq.int(first_bad, length(rows))]] <- FALSE
      rows <- rows[seq_len(first_bad - 1L)]
      warnings <- c(warnings,
        "A Kaplan-Meier curve was truncated at its first invalid time bin.")
    }
    if (length(rows) > 0L) {
      risk <- suppressWarnings(as.numeric(frame[[contract$at_risk]][rows]))
      events <- suppressWarnings(as.numeric(frame[[contract$events]][rows]))
      survival[rows] <- cumprod(1 - events / risk)
    }
  }
  frame[[contract$survival]] <- survival
  frame <- frame[keep & is.finite(survival), , drop = FALSE]
  if (nrow(frame) == 0L) {
    return(list(result = NULL, warnings = unique(c(
      warnings, "No complete Kaplan-Meier curve remained to pool."
    ))))
  }
  ordering <- c(contract$strata, contract$order)
  frame <- frame[do.call(order, frame[ordering]), , drop = FALSE]
  rownames(frame) <- NULL
  list(result = frame[, names(contract$columns), drop = FALSE],
       warnings = unique(warnings))
}

#' Pool an analysis-catalog result using only its server-owned contract
#'
#' @param per_site Named per-server data frames.
#' @param contract Valid pooling contract from analysis metadata.
#' @param policy Suppression policy: \code{"strict"} or
#'   \code{"pooled_only_ok"}.
#' @param harmonization Optional negotiated federation contract.
#' @return List with \code{result}, \code{warnings}, and
#'   \code{harmonization}.
#' @keywords internal
.pool_analysis_contract <- function(per_site, contract,
                                    policy = c("strict", "pooled_only_ok"),
                                    harmonization = NULL) {
  policy <- match.arg(policy)
  .validate_analysis_pooling_contract(contract, per_site)
  strategy <- contract$strategy
  if (identical(strategy, "dqd_network")) return(.pool_dqd_network(per_site))
  if (identical(strategy, "not_poolable")) {
    return(list(result = NULL, warnings = contract$reason,
                harmonization = harmonization))
  }
  if (length(per_site) == 1L && strategy %in% c("tabular", "kaplan_meier")) {
    result <- per_site[[1L]]
    return(list(result = result, warnings = character(0),
                harmonization = harmonization))
  }
  if (length(per_site) > 1L &&
      .analysis_pooling_contract_uses_counts(contract) &&
      !is.null(harmonization) && !isTRUE(harmonization$poolable_counts)) {
    .analysis_pooling_fail(
      "server count contracts are incompatible across the federation."
    )
  }

  out <- switch(
    strategy,
    tabular = .pool_analysis_tabular(per_site, contract, policy = policy),
    effect_estimate = .pool_analysis_effect(per_site, contract,
                                            policy = policy),
    kaplan_meier = .pool_analysis_kaplan_meier(per_site, contract,
                                              policy = policy)
  )
  if (length(per_site) > 1L &&
      .analysis_pooling_contract_uses_counts(contract)) {
    out$warnings <- c(
      out$warnings %||% character(0),
      "Pooled counts are sums of site-level releases; a person represented in multiple databases contributes once per database."
    )

  }
  out$warnings <- unique(out$warnings %||% character(0))
  out$harmonization <- harmonization
  out
}

#' Dispatch pooling by result type
#'
#' @param per_site Named list of per-server results
#' @param result_type Character; one of the recognized result types
#' @param policy Character; "strict" or "pooled_only_ok"
#' @param harmonization Optional negotiated federation contract.
#' @param options Named list of request options that shape the pooled view
#'   (\code{metric} and \code{top_n} for concept prevalence).
#' @return List with $result and $warnings
#' @keywords internal
.pool_result <- function(per_site, result_type, policy = "strict",
                         harmonization = NULL, options = list()) {
  policy <- match.arg(policy, c("strict", "pooled_only_ok"))
  # These heterogeneous readers do not carry a per-cell contributor contract.
  # Incomplete statistics remain unavailable; contracted analyses and DQD can
  # explicitly identify partial contributors.
  policy <- "strict"
  aggregate_errors <- attr(per_site, "ds_errors") %||% list()
  if (policy == "strict" && length(aggregate_errors) > 0L) {
    unavailable <- names(aggregate_errors)
    if (is.null(unavailable) || any(!nzchar(unavailable))) {
      unavailable <- rep("<unknown>", length(aggregate_errors))
    }
    return(list(
      result = NULL,
      warnings = paste0(
        "Strict pooling failed: incomplete federation; unavailable server(s): ",
        paste(unavailable, collapse = ", "), "."
      ),
      harmonization = harmonization
    ))
  }
  if (is.null(harmonization)) {
    harmonization <- .pooling_harmonization_for_servers(names(per_site))
  }
  if (length(per_site) > 1L && !is.null(harmonization) &&
      !isTRUE(harmonization$poolable_counts)) {
    return(list(result = NULL,
      warnings = "Federation metadata are incomplete or incompatible.",
      harmonization = harmonization))
  }

  out <- switch(result_type,

    "table_stats" = {
      # per_site[[srv]] is a list with $rows, $persons and optionally
      # $date_range. Each statistic is pooled on its own: a statistic a server
      # did not release (suppressed or not requested) is unknown there.
      warnings <- character(0)
      result <- list()
      for (stat in c("rows", "persons")) {
        requested <- any(vapply(per_site, function(s) {
          is.list(s) && (stat %in% names(s) ||
                           isTRUE(s[[paste0(stat, "_suppressed")]]))
        }, logical(1)))
        if (!requested) next
        counts <- vapply(per_site, function(s) {
          if (is.list(s) && !is.null(s[[stat]]) &&
              !isTRUE(s[[paste0(stat, "_suppressed")]])) {
            as.numeric(s[[stat]])
          } else NA_real_
        }, numeric(1))
        names(counts) <- names(per_site)
        pooled_stat <- .pool_counts(counts, policy)
        warnings <- c(warnings, pooled_stat$warnings)
        result[[stat]] <- pooled_stat$result %||% NA_real_
      }
      ranges <- lapply(per_site, function(s) {
        if (is.list(s) && is.list(s$date_range)) s$date_range else NULL
      })
      has_range <- !vapply(ranges, is.null, logical(1))
      if (any(has_range)) {
        columns <- unique(vapply(ranges[has_range], function(r) {
          as.character(r$column %||% NA_character_)
        }, character(1)))
        if (!all(has_range) && identical(policy, "strict")) {
          warnings <- c(warnings, paste0(
            "date_range was not pooled: not every server released one."))
        } else if (length(columns) != 1L) {
          warnings <- c(warnings, paste0(
            "date_range was not pooled: servers use different date columns."))
        } else {
          months <- function(field) {
            vapply(ranges[has_range], function(r) r[[field]] %||% NA_character_,
                   character(1))
          }
          result$date_range <- list(
            column = columns,
            min_month = min(as.character(months("min_month"))),
            max_month = max(as.character(months("max_month")))
          )
          if (!all(has_range)) {
            warnings <- c(warnings, paste0(
              "date_range spans only the servers that released one."))
          }
        }
      }

      list(result = if (length(result) > 0L) result else NULL,
           warnings = warnings)
    },

    "column_stats" = {
      # Person-bearing OMOP tables are longitudinal: the server reduces repeated
      # rows to one numeric value per person before computing mean and SD. Row
      # counts remain useful output, but they are not valid statistical weights.
      counts <- vapply(per_site, function(s) {
        if (is.list(s) && !is.null(s$n_total)) as.numeric(s$n_total)
        else if (is.list(s) && !is.null(s$count)) as.numeric(s$count)
        else NA_real_
      }, numeric(1))
      names(counts) <- names(per_site)

      means <- vapply(per_site, function(s) {
        if (is.list(s) && !is.null(s$mean)) as.numeric(s$mean) else NA_real_
      }, numeric(1))
      names(means) <- names(per_site)

      pool_n <- .pool_counts(counts, policy)

      has_person_counts <- vapply(per_site, function(s) {
        is.list(s) && !is.null(s$n_persons)
      }, logical(1))
      person_counts <- vapply(per_site, function(s) {
        if (is.list(s) && !is.null(s$n_persons)) as.numeric(s$n_persons)
        else NA_real_
      }, numeric(1))
      names(person_counts) <- names(per_site)
      pool_persons <- if (any(has_person_counts)) {
        .pool_counts(person_counts, policy)
      } else list(result = NULL, warnings = character(0))

      missing_counts <- vapply(per_site, function(s) {
        if (!is.list(s)) return(NA_real_)
        if (is.null(s$n_missing)) return(NA_real_)
        as.numeric(s$n_missing)
      }, numeric(1))
      names(missing_counts) <- names(per_site)
      pool_missing <- .pool_counts(missing_counts, policy)

      # n_missing is person-unit when n_persons is returned, otherwise record-
      # unit. An explicit NA is a suppressed count and must not fall back to a
      # larger denominator.
      n_eff <- ifelse(has_person_counts, person_counts, counts) - missing_counts
      n_eff[!is.finite(n_eff) | n_eff < 0] <- NA_real_
      names(n_eff) <- names(per_site)
      has_mean <- any(vapply(per_site, function(s) "mean" %in% names(s), logical(1)))
      pool_mean <- if (has_mean) .pool_means(means, n_eff, policy) else
        list(result = NULL, warnings = character(0))

      # Pooled SD via the sum-of-squares identity (delegated to .pool_variance):
      #   pooled_var = (Σ(n_i-1)·var_i + Σ n_i·(mean_i - mean_pool)^2) / (N-1)
      # The same contributor count must weight the SD. A site that suppresses SD
      # cannot be silently omitted under strict policy.
      sds <- vapply(per_site, function(s) {
        if (is.list(s) && !is.null(s$sd)) as.numeric(s$sd) else NA_real_
      }, numeric(1))
      names(sds) <- names(per_site)

      pooled_sd <- NULL
      sd_warnings <- character(0)
      has_sd <- any(vapply(per_site, function(s) "sd" %in% names(s), logical(1)))
      if (has_sd) {
        vars <- sds^2
        pool_var <- .pool_variance(vars, means, n_eff, policy = policy)
        if (!is.null(pool_var$result)) {
          pooled_sd <- sqrt(max(pool_var$result, 0))
        }
        sd_warnings <- pool_var$warnings
      }

      warnings <- c(pool_n$warnings, pool_persons$warnings,
                    pool_missing$warnings, pool_mean$warnings, sd_warnings)
      result <- if (!is.null(pool_n$result)) {
        out <- list(n_total = pool_n$result)
        if (has_mean) out$mean <- pool_mean$result %||% NA_real_
        if (any(has_person_counts)) {
          out$n_persons <- pool_persons$result %||% NA_real_
        }
        out$n_missing <- pool_missing$result %||% NA_real_
        if (has_sd) out$sd <- pooled_sd %||% NA_real_
        if (any(vapply(per_site, function(s) "n_distinct" %in% names(s), logical(1)))) {
          distinct <- vapply(per_site, function(s) {
            if (is.null(s$n_distinct)) NA_real_ else as.numeric(s$n_distinct)
          }, numeric(1))
          complete <- length(aggregate_errors) == 0L &&
            all(is.finite(distinct) & distinct >= 0)
          out$n_distinct <- NA_real_
          out$n_distinct_max <- if (complete) max(distinct) else NA_real_
          out$n_distinct_sum <- if (complete) sum(distinct) else NA_real_
          out$n_distinct_basis <- paste0(
            "Cross-site overlap is unknown: n_distinct is NA; n_distinct_max ",
            "is a lower bound and n_distinct_sum an upper bound. Both bounds ",
            "are NA unless every site released its cardinality.")
        }
        out
      } else NULL

      list(result = result, warnings = warnings)
    },

    "domain_coverage" = {
      # per_site[[srv]] is a data.frame with table_name, n_records, n_persons, etc.
      all_dfs <- list()
      for (srv in names(per_site)) {
        df <- per_site[[srv]]
        if (is.data.frame(df) && nrow(df) > 0) {
          df$.server <- srv
          all_dfs[[srv]] <- df
        } else if (identical(policy, "strict")) {
          return(list(
            result = NULL,
            warnings = paste0("Strict pooling failed: ", .pool_frame_problem(df, "domain coverage", srv))
          ))
        }
      }
      if (length(all_dfs) == 0) {
        return(list(result = NULL, warnings = "No valid domain coverage data"))
      }
      combined <- .bind_result_frames(all_dfs)
      rownames(combined) <- NULL

      # Sum counts per table (propagate NA if any server has NA)
      tables <- unique(combined$table_name)
      pooled_rows <- list()
      incomplete <- character(0)
      for (tbl in tables) {
        sub <- combined[combined$table_name == tbl, , drop = FALSE]
        complete <- length(unique(sub$.server)) == length(per_site) &&
          !anyDuplicated(sub$.server)
        if (!complete) incomplete <- c(incomplete, as.character(tbl))
        row <- list(table_name = tbl)
        if ("n_records" %in% names(sub)) {
          row$n_records <- if ((!complete && identical(policy, "strict")) ||
                               any(is.na(sub$n_records))) NA_real_
                           else sum(sub$n_records)
        }
        if ("n_persons" %in% names(sub)) {
          row$n_persons <- if ((!complete && identical(policy, "strict")) ||
                               any(is.na(sub$n_persons))) NA_real_
                           else sum(sub$n_persons)
        }
        pooled_rows[[length(pooled_rows) + 1]] <- as.data.frame(row,
          stringsAsFactors = FALSE)
      }
      result <- do.call(rbind, pooled_rows)
      rownames(result) <- NULL
      warnings <- if (length(incomplete) > 0L) {
        paste0(
          "Domain rows absent on at least one server were not treated as zero: ",
          paste(unique(incomplete), collapse = ", "), "."
        )
      } else character(0)
      list(result = result, warnings = warnings)
    },

    "missingness" = {
      # per_site[[srv]] is a data.frame with column_name, n_total, n_missing,
      # missing_rate. Servers older than dsOMOP 2.10.9 return the rate only:
      # a rate cannot be pooled without the counts behind it.
      older <- names(per_site)[vapply(per_site, function(df) {
        is.data.frame(df) && "missing_rate" %in% names(df) &&
          !all(c("n_total", "n_missing") %in% names(df))
      }, logical(1))]
      older_warning <- character(0)
      if (length(older) > 0L) {
        older_warning <- paste0(
          "Missingness from server(s) ", paste(older, collapse = ", "),
          " has rates without the released counts behind them (dsOMOP 2.10.8 ",
          "or older), so it cannot be pooled; dsOMOP 2.10.9 servers return ",
          "the counts.")
        if (identical(policy, "strict") ||
            length(older) == length(per_site)) {
          return(list(result = NULL, warnings = older_warning))
        }
        per_site <- per_site[setdiff(names(per_site), older)]
      }
      all_dfs <- list()
      for (srv in names(per_site)) {
        df <- per_site[[srv]]
        if (is.data.frame(df) && nrow(df) > 0 &&
            all(c("column_name", "n_total", "n_missing") %in% names(df))) {
          df$.server <- srv
          all_dfs[[srv]] <- df
        } else if (identical(policy, "strict")) {
          return(list(
            result = NULL,
            warnings = paste0("Strict pooling failed: ", .pool_frame_problem(df, "missingness result", srv))
          ))
        }
      }
      if (length(all_dfs) == 0) {
        return(list(result = NULL, warnings = "No valid missingness data"))
      }

      # Pool per column: sum n_missing / sum n_total
      combined <- .bind_result_frames(all_dfs)
      cols <- unique(combined$column_name)
      pooled_rows <- list()
      incomplete <- character(0)
      for (col in cols) {
        sub <- combined[combined$column_name == col, , drop = FALSE]
        complete <- length(unique(sub$.server)) == length(per_site) &&
          !anyDuplicated(sub$.server)
        suppressed <- any(is.na(sub$n_total)) || any(is.na(sub$n_missing))
        unknown <- suppressed || (!complete && identical(policy, "strict"))
        if (!complete) incomplete <- c(incomplete, as.character(col))
        total <- if (unknown) NA_real_ else sum(sub$n_total, na.rm = TRUE)
        missing <- if (unknown) NA_real_ else sum(sub$n_missing, na.rm = TRUE)
        rate <- if (!is.na(total) && total > 0 && !is.na(missing)) {
          missing / total
        } else NA_real_
        pooled_rows[[length(pooled_rows) + 1]] <- data.frame(
          column_name = col, n_total = total, n_missing = missing,
          missing_rate = rate, stringsAsFactors = FALSE
        )
      }
      result <- do.call(rbind, pooled_rows)
      rownames(result) <- NULL
      warnings <- if (length(incomplete) > 0L) {
        paste0(
          "Missingness columns absent on at least one server were not treated ",
          "as zero: ", paste(unique(incomplete), collapse = ", "), "."
        )
      } else character(0)
      list(result = result, warnings = c(older_warning, warnings))
    },

    "value_counts" = {
      # Top values (data frames with value, n, n_persons, concept_name). Every
      # count column is summed per value.
      if (isTRUE(options$concept_values) || any(vapply(per_site, function(df) {
        is.data.frame(df) && "concept_name" %in% names(df)
      }, logical(1)))) per_site <- .canonical_concept_frames(per_site, "value")
      metric <- if (any(vapply(per_site, function(df) {
        is.data.frame(df) && "n" %in% names(df)
      }, logical(1)))) "n" else "count"
      adapted <- Filter(function(df) is.data.frame(df) && nrow(df) > 0,
                        per_site)
      k <- if (length(adapted) > 0) max(vapply(adapted, nrow, integer(1))) else 20
      .pool_top_k(per_site, metric, k, policy, key_cols = "value",
                  sum_cols = c("n", "n_persons", "n_records", "count"))
    },

    "concept_prevalence" = {
      # Rank by the requested metric and cut at the requested top_n; both
      # n_persons and n_records are summed per concept (and per source table
      # for a global ranking).
      metric <- if (identical(options$metric, "records")) "n_records" else
        "n_persons"
      has_metric <- any(vapply(per_site, function(df) {
        is.data.frame(df) && metric %in% names(df)
      }, logical(1)))
      if (!has_metric) {
        metric <- setdiff(c("n_persons", "n_records"), metric)[[1L]]
      }
      frames <- Filter(is.data.frame, per_site)
      k <- suppressWarnings(as.integer(options$top_n %||% NA_integer_))
      if (length(k) != 1L || is.na(k) || k < 1L) {
        k <- if (length(frames) > 0L) max(vapply(frames, nrow, integer(1))) else 50L
      }
      keys <- c("concept_id", if (any(vapply(frames, function(df) {
        "source_table" %in% names(df)
      }, logical(1)))) "source_table")
      .pool_top_k(per_site, metric, k, policy, key_cols = keys,
                  sum_cols = c("n_persons", "n_records"))
    },

    "histogram" = {
      .pool_histograms(per_site, policy)
    },

    "date_counts" = {
      # Period is the key. Never adapt rows to seq_len(): a server may omit a
      # suppressed month/year, in which case positional pooling would silently
      # add different calendar periods together.
      valid <- list()
      warnings <- character(0)
      for (srv in names(per_site)) {
        df <- per_site[[srv]]
        ok <- is.data.frame(df) && nrow(df) > 0L &&
          all(c("period", "n_records") %in% names(df)) &&
          !anyNA(df$period) && !anyDuplicated(as.character(df$period))
        if (ok) {
          valid[[srv]] <- df
        } else if (policy == "strict") {
          return(list(
            result = NULL,
            warnings = paste0("Strict pooling failed: ", .pool_frame_problem(df, "date counts", srv))))
        } else {
          warnings <- c(warnings,
                        paste0("Dropped server: ", .pool_frame_problem(df, "date counts", srv)))
        }
      }
      if (length(valid) == 0L) {
        return(list(result = NULL,
                    warnings = c(warnings, "No valid date counts to pool")))
      }

      period_sets <- lapply(valid, function(df) as.character(df$period))
      same_periods <- all(vapply(period_sets[-1L], setequal, logical(1),
                                 period_sets[[1L]]))
      if (policy == "strict" && !same_periods) {
        return(list(
          result = NULL,
          warnings = paste0("Strict pooling failed: servers returned different ",
                            "calendar periods (possibly locally suppressed).")))
      }
      periods <- sort(Reduce(intersect, period_sets))
      if (length(periods) == 0L) {
        return(list(result = NULL,
                    warnings = c(warnings,
                                 "No common calendar periods to pool")))
      }
      if (!same_periods) {
        warnings <- c(warnings,
          "Pooled only the exact calendar-period intersection across servers.")
      }

      count_cols <- c("n_records", "n_persons")
      count_cols <- count_cols[vapply(count_cols, function(column) {
        any(vapply(valid, function(df) column %in% names(df), logical(1)))
      }, logical(1))]
      pooled <- data.frame(period = periods, stringsAsFactors = FALSE)
      safe <- rep(TRUE, length(periods))
      for (column in count_cols) {
        matrix_values <- vapply(valid, function(df) {
          if (!column %in% names(df)) return(rep(NA_real_, length(periods)))
          as.numeric(df[[column]][match(periods, as.character(df$period))])
        }, numeric(length(periods)))
        if (is.null(dim(matrix_values))) {
          matrix_values <- matrix(matrix_values, nrow = length(periods))
        }
        if (identical(column, "n_records")) {
          safe <- safe & apply(matrix_values, 1L, function(x) !anyNA(x))
        } else if (anyNA(matrix_values)) {
          warnings <- c(warnings, paste0(column,
            " is NA for periods with an unavailable per-site count."))
        }
        pooled[[column]] <- rowSums(matrix_values, na.rm = FALSE)
      }
      if (policy == "strict" && !all(safe)) {
        return(list(
          result = NULL,
          warnings = "Strict pooling failed: a common period was suppressed."))
      }
      pooled <- pooled[safe, , drop = FALSE]
      rownames(pooled) <- NULL
      if (nrow(pooled) == 0L) {
        return(list(result = NULL,
                    warnings = c(warnings,
                                 "No disclosure-safe common periods to pool")))
      }
      list(result = pooled, warnings = warnings)
    },

    "concept_drilldown" = {
      # Composite: pool the additive parts (summary counts, histogram bins,
      # categorical values, yearly counts), span the date range, and carry the
      # non-additive parts as NA with a reason.
      warnings <- character(0)
      summaries <- lapply(per_site, function(s) {
        if (is.list(s) && is.list(s$summary)) s$summary else NULL
      })
      summary_count <- function(field) {
        values <- vapply(summaries, function(x) {
          if (is.null(x) || is.null(x[[field]])) NA_real_ else
            as.numeric(x[[field]])
        }, numeric(1))
        names(values) <- names(per_site)
        values
      }
      pool_rec <- .pool_counts(summary_count("n_records"), policy)
      pool_per <- .pool_counts(summary_count("n_persons"), policy)
      warnings <- c(warnings, pool_rec$warnings, pool_per$warnings)
      consensus <- function(field) {
        values <- lapply(summaries, `[[`, field)
        if (length(values) && all(vapply(values, function(x) {
          length(x) == 1L && identical(x, values[[1L]])
        }, logical(1)))) values[[1L]] else NA
      }
      pooled_summary <- if (!is.null(pool_rec$result)) {
        n_persons <- pool_per$result %||% NA_real_
        list(
          concept_id = consensus("concept_id"),
          concept_name = consensus("concept_name"),
          n_records = pool_rec$result,
          n_persons = n_persons,
          records_per_person_mean = if (is.finite(n_persons) && n_persons > 0) {
            round(pool_rec$result / n_persons, 2)
          } else NA_real_,
          pct_persons_multi = NA_real_
        )
      } else NULL
      if (!is.null(pooled_summary)) {
        warnings <- c(warnings, paste0(
          "pct_persons_multi is not additive across servers and is NA in the ",
          "pooled summary; records_per_person_mean is the ratio of the pooled ",
          "counts."))
      }

      # Pool histograms if present
      hist_data <- lapply(per_site, function(s) s$numeric_summary$histogram)
      pooled_histogram <- NULL
      if (any(!vapply(hist_data, is.null, logical(1)))) {
        ph <- .pool_histograms(hist_data, policy)
        pooled_histogram <- ph$result
        warnings <- c(warnings, ph$warnings)
      }

      # Pool categorical values if present
      cat_data <- lapply(per_site, function(s) s$categorical_values)
      cat_frames <- Filter(is.data.frame, cat_data)
      pooled_categorical <- NULL
      if (length(cat_frames) > 0) {
        metric <- if ("n" %in% names(cat_frames[[1]])) "n" else "count"
        k <- max(vapply(cat_frames, nrow, integer(1)))
        key <- if (all(vapply(cat_frames, function(df) {
          "value_as_concept_id" %in% names(df)
        }, logical(1)))) "value_as_concept_id" else "concept_id"
        pc <- .pool_top_k(cat_data, metric, k, policy, key_cols = key,
                          sum_cols = c("n", "n_persons"))
        pooled_categorical <- pc$result
        warnings <- c(warnings, pc$warnings)
      }

      # Date coverage: the span of the servers' supported months, with the
      # yearly counts summed per period.
      ranges <- lapply(per_site, function(s) {
        if (is.list(s) && is.list(s$date_range)) s$date_range else NULL
      })
      has_range <- !vapply(ranges, is.null, logical(1))
      pooled_range <- NULL
      if (any(has_range)) {
        columns <- unique(vapply(ranges[has_range], function(r) {
          as.character(r$column %||% NA_character_)
        }, character(1)))
        if (!all(has_range) && identical(policy, "strict")) {
          warnings <- c(warnings,
            "date_range was not pooled: not every server released one.")
        } else if (length(columns) != 1L) {
          warnings <- c(warnings,
            "date_range was not pooled: servers use different date columns.")
        } else {
          months <- function(field) {
            vapply(ranges[has_range], function(r) r[[field]] %||% NA_character_,
                   character(1))
          }
          yearly <- lapply(ranges[has_range], `[[`, "date_counts")
          pooled_years <- if (all(vapply(yearly, is.data.frame, logical(1)))) {
            years <- .pool_result(yearly, "date_counts", policy)
            warnings <- c(warnings, years$warnings)
            years$result
          } else NULL
          pooled_range <- list(
            column = columns,
            min_month_safe = min(months("min_month_safe")),
            max_month_safe = max(months("max_month_safe")),
            date_counts = pooled_years
          )
        }
      }

      # Missingness: a ratio of sums needs the counts behind each rate.
      miss <- lapply(per_site, function(s) {
                       if (is.list(s)) s$missingness else NULL
                     })
      pooled_missingness <- NULL
      if (any(vapply(miss, is.data.frame, logical(1)))) {
        if (all(vapply(Filter(is.data.frame, miss), function(df) {
          all(c("n_total", "n_missing") %in% names(df))
        }, logical(1)))) {
          pm <- .pool_result(miss, "missingness", policy)
          pooled_missingness <- pm$result
          warnings <- c(warnings, pm$warnings)
        } else {
          columns <- unique(unlist(lapply(miss, function(df) {
            as.character(df$column_name)
          }), use.names = FALSE))
          pooled_missingness <- data.frame(
            column_name = columns, missing_rate = rep(NA_real_, length(columns)),
            stringsAsFactors = FALSE)
          warnings <- c(warnings, paste0(
            "Drilldown missingness rates are NA in the pooled profile: the ",
            "servers return rates without the counts behind them."))
        }
      }

      # Quantiles: NOT pooled
      warnings <- c(warnings, "Quantiles cannot be safely pooled without individual-level data")

      result <- list(
        summary = pooled_summary,
        numeric_summary = if (!is.null(pooled_histogram))
          list(histogram = pooled_histogram, quantiles = NULL) else NULL,
        categorical_values = pooled_categorical,
        date_range = pooled_range,
        missingness = pooled_missingness
      )
      list(result = if (is.null(pooled_summary)) NULL else result,
           warnings = warnings)
    },

    "concept_locate" = {
      # Row-bind + sum counts per concept/table pair
      all_dfs <- list()
      for (srv in names(per_site)) {
        df <- per_site[[srv]]
        if (is.data.frame(df) && nrow(df) > 0) {
          df$.server <- srv
          all_dfs[[srv]] <- df
        } else if (identical(policy, "strict")) {
          return(list(
            result = NULL,
            warnings = paste0("Strict pooling failed: ", .pool_frame_problem(df, "concept locator", srv))
          ))
        }
      }
      if (length(all_dfs) == 0) {
        return(list(result = NULL, warnings = "No valid locator data"))
      }
      combined <- .bind_result_frames(all_dfs)
      rownames(combined) <- NULL

      # Aggregate by concept_id + table_name + concept_column
      group_cols <- intersect(c("concept_id", "table_name", "concept_column"),
                              names(combined))
      if (length(group_cols) == 0) {
        return(list(result = combined, warnings = character(0)))
      }

      groups <- split(
        combined, .analysis_pooling_key(combined, group_cols), drop = TRUE
      )
      pooled_rows <- lapply(groups, function(sub) {
        row <- sub[1, group_cols, drop = FALSE]
        complete <- length(unique(sub$.server)) == length(per_site) &&
          !anyDuplicated(sub$.server)
        if ("n_records" %in% names(sub)) {
          row$n_records <- if ((!complete && identical(policy, "strict")) ||
                               any(is.na(sub$n_records))) NA_real_ else
            sum(sub$n_records)
        }
        if ("n_persons" %in% names(sub)) {
          row$n_persons <- if ((!complete && identical(policy, "strict")) ||
                               any(is.na(sub$n_persons))) NA_real_ else
            sum(sub$n_persons)
        }
        row
      })
      result <- do.call(rbind, pooled_rows)
      rownames(result) <- NULL
      count_cols <- intersect(c("n_records", "n_persons"), names(result))
      if (identical(policy, "strict") && length(count_cols) > 0L) {
        keep <- !apply(result[count_cols], 1L, function(x) all(is.na(x)))
        result <- result[keep, , drop = FALSE]
      }
      list(
        result = result,
        warnings = if (nrow(result) < length(groups)) {
          "Concept/table groups absent or suppressed on a server were omitted."
        } else character(0)
      )
    },

    "achilles_results" = {
      # Sum count_value per (analysis_id, stratum_1..5) across servers
      all_dfs <- list()
      for (srv in names(per_site)) {
        df <- per_site[[srv]]
        if (is.data.frame(df) && nrow(df) > 0 &&
            all(c("analysis_id", "count_value") %in% names(df))) {
          df$.server <- srv
          all_dfs[[srv]] <- df
        } else {
          if (policy == "strict") {
            return(list(
              result = NULL,
              warnings = paste0("Strict pooling failed: ", .pool_frame_problem(df, "Achilles results", srv))
            ))
          }
        }
      }
      if (length(all_dfs) == 0) {
        return(list(result = NULL, warnings = "No valid Achilles results to pool"))
      }

      combined <- .bind_result_frames(all_dfs)
      rownames(combined) <- NULL

      # Group by analysis_id + all strata
      key_cols <- c("analysis_id", "stratum_1", "stratum_2", "stratum_3",
                     "stratum_4", "stratum_5")
      key_cols <- intersect(key_cols, names(combined))

      # Replace NA strata with sentinel for grouping
      for (kc in key_cols[-1]) {
        combined[[kc]][is.na(combined[[kc]])] <- "__NA__"
      }

      groups <- split(combined, combined[key_cols], drop = TRUE)
      incomplete <- FALSE
      pooled_rows <- lapply(groups, function(sub) {
        row <- sub[1, key_cols, drop = FALSE]
        vals <- sub$count_value
        complete <- length(unique(sub$.server)) == length(per_site) &&
          !anyDuplicated(sub$.server)
        if (!complete) incomplete <<- TRUE
        # Fix E: ALWAYS propagate suppression. If any site suppressed a cell
        # (NA/missing), pooled must be suppressed too — otherwise na.rm=TRUE
        # would undo per-site disclosure controls and enable subtraction attacks.
        if (any(is.na(vals)) || (!complete && identical(policy, "strict"))) {
          row$count_value <- NA_real_
        } else {
          row$count_value <- sum(vals)
        }
        row
      })
      result <- do.call(rbind, pooled_rows)
      rownames(result) <- NULL

      # Drop pooled rows that were suppressed (no hints in pooled output either)
      result <- result[!is.na(result$count_value), , drop = FALSE]

      # Restore NA sentinels
      for (kc in key_cols[-1]) {
        result[[kc]][result[[kc]] == "__NA__"] <- NA_character_
      }

      list(
        result = result,
        warnings = if (incomplete) {
          "Achilles strata absent on at least one server were not treated as zero."
        } else character(0)
      )
    },

    "achilles_distribution" = {
      # Weighted distribution aggregation across servers
      all_dfs <- list()
      warnings <- character(0)
      for (srv in names(per_site)) {
        df <- per_site[[srv]]
        if (is.data.frame(df) && nrow(df) > 0 &&
            all(c("analysis_id", "count_value", "avg_value") %in% names(df))) {
          df$.server <- srv
          all_dfs[[srv]] <- df
        } else {
          if (policy == "strict") {
            return(list(
              result = NULL,
              warnings = paste0("Strict pooling failed: ", .pool_frame_problem(df, "Achilles dist", srv))
            ))
          }
          warnings <- c(warnings, paste0("Dropped server: ", .pool_frame_problem(df, "distribution", srv)))
        }
      }
      if (length(all_dfs) == 0) {
        return(list(result = NULL, warnings = c(warnings, "No valid Achilles distributions to pool")))
      }

      combined <- .bind_result_frames(all_dfs)
      rownames(combined) <- NULL

      # Native distribution analyses key their strata by the concept, gender
      # or age decile they describe rather than by stratum_* columns.
      key_cols <- c("analysis_id", "stratum_1", "stratum_2", "stratum_3",
                     "stratum_4", "stratum_5", "concept_id",
                     "gender_concept_id", "age_decile")
      key_cols <- intersect(key_cols, names(combined))
      label_cols <- intersect(c("concept_name", "gender_name"), names(combined))

      group_key <- do.call(paste, c(lapply(combined[key_cols], function(x)
        ifelse(is.na(x), "\r", as.character(x))), sep = "\t"))
      groups <- split(combined, group_key, drop = TRUE)
      incomplete <- FALSE
      pooled_rows <- lapply(groups, function(sub) {
        row <- sub[1, c(key_cols, label_cols), drop = FALSE]
        counts <- sub$count_value
        complete <- length(unique(sub$.server)) == length(per_site) &&
          !anyDuplicated(sub$.server)
        if (!complete) incomplete <<- TRUE
        # Fix E: ALWAYS propagate suppression for distributions too
        if (any(is.na(counts)) ||
            (!complete && identical(policy, "strict"))) {
          row$count_value <- NA_real_
          row$avg_value <- NA_real_
          row$stdev_value <- NA_real_
          row$median_value <- NA_real_
          row$p10_value <- NA_real_
          row$p25_value <- NA_real_
          row$p75_value <- NA_real_
          row$p90_value <- NA_real_
          return(row)
        }

        n <- counts
        N <- sum(n)
        row$count_value <- N

        # Weighted mean. NON-DISCLOSURE INVARIANT: the server masks avg_value/
        # stdev_value to NA for any site whose count_value < nfilter_tab
        # (small-sample suppression). The !any(is.na(avgs)) guard therefore
        # makes the pooled mean/SD computable ONLY when every contributing site
        # was >= nfilter_tab, so the pooled N is itself >= nfilter_tab. Do not
        # weaken this guard — it is what keeps pooled avg/stdev non-disclosive.
        avgs <- sub$avg_value
        row$avg_value <- if (N > 0 && !any(is.na(avgs))) {
          sum(n * avgs) / N
        } else NA_real_

        # Fix F: min/max are NEVER pooled (extreme values can identify
        # individuals, and server no longer returns them)

        # Pooled stdev via Cochrane formula
        if ("stdev_value" %in% names(sub) && N > 1 && !any(is.na(avgs))) {
          sds <- sub$stdev_value
          if (!any(is.na(sds))) {
            pooled_mean <- row$avg_value
            within_ss <- sum((n - 1) * sds^2)
            between_ss <- sum(n * (avgs - pooled_mean)^2)
            row$stdev_value <- sqrt((within_ss + between_ss) / (N - 1))
          } else {
            row$stdev_value <- NA_real_
          }
        } else {
          row$stdev_value <- NA_real_
        }

        # ds.quantileMean combines site quantiles using released sample sizes.
        for (column in intersect(c("p05_value", "p10_value", "p25_value", "median_value",
            "p75_value", "p90_value", "p95_value"), names(sub))) {
          row[[column]] <- if (N > 0 && all(is.finite(sub[[column]])))
            sum(n * sub[[column]]) / N else NA_real_
        }

        row
      })
      result <- do.call(rbind, pooled_rows)
      rownames(result) <- NULL

      # Drop suppressed rows from pooled output (no hints)
      result <- result[!is.na(result$count_value), , drop = FALSE]

      warnings <- c(warnings,
        "Pooled quantiles use the ds.quantileMean weighted approximation.")
      if (incomplete) {
        warnings <- c(
          warnings,
          "Achilles distribution strata absent on a server were not treated as zero."
        )
      }
      list(result = result, warnings = warnings)
    },

    "crosstab" = {
      .pool_crosstab(per_site, policy)
    },

    # Default: no pooling
    {
      list(result = NULL,
           warnings = paste0("Unknown result type for pooling: ", result_type))
    }
  )
  if (is.list(out)) {
    shaped <- .complete_pooled_shape(out$result, per_site)
    out["result"] <- list(shaped$result)
    out$warnings <- unique(c(out$warnings, shaped$warnings))
    out$harmonization <- harmonization

  }
  out
}

#' Pool a server cross-tab object by cell-wise summation
#'
#' Each server returns a cross-tab list with \code{$counts} (a matrix whose
#' dimnames are row x col labels, NA for suppressed cells) or, when stratified,
#' \code{$stratified = TRUE} with \code{$strata} (a named list of slices). This
#' helper sums \code{n} per (row, col) cell key across sites. A cell that is
#' absent on any site (its row/col label not present) or NA (suppressed) on any
#' site is suppressed in the pooled table: under \code{strict} it renders as
#' \code{NA}; this fail-closed behaviour prevents subtraction attacks.
#'
#' @param per_site Named list of server cross-tab objects.
#' @param policy Character; "strict" or "pooled_only_ok".
#' @return List with $result and $warnings.
#' @keywords internal
.pool_crosstab <- function(per_site, policy = "strict") {
  policy <- match.arg(policy, c("strict", "pooled_only_ok"))
  # Stratified: pool each slice independently; never combine across strata
  # (the union of slices == the unstratified total, which is never published).
  is_strat <- vapply(per_site, function(s) {
    is.list(s) && isTRUE(s$stratified)
  }, logical(1))
  if (any(is_strat)) {
    warnings <- character(0)
    if (!all(is_strat) && identical(policy, "strict")) {
      return(list(
        result = NULL,
        warnings = "Strict pooling failed: mixed stratified/unstratified cross-tabs."
      ))
    }
    strat_sites <- per_site[is_strat]
    if (!all(is_strat)) {
      warnings <- c(
        warnings,
        "Dropped unstratified server results from a stratified cross-tab."
      )
    }
    stratify_by <- strat_sites[[1]]$stratify_by
    site_keys <- lapply(strat_sites, function(s) {
      keys <- s$strata_keys %||% names(s$strata)
      if (grepl("(^|_)concept_id$", s$stratify_by %||% ""))
        .conceptIdKey(keys) else as.character(keys)
    })
    if (any(vapply(seq_along(strat_sites), function(i) {
      length(site_keys[[i]]) != length(strat_sites[[i]]$strata) || anyNA(site_keys[[i]])
    }, logical(1)))) return(list(result = NULL,
      warnings = c(warnings, "Cross-tab stratum identities are incomplete.")))
    all_levels <- unique(unlist(site_keys, use.names = FALSE))
    duplicate_keys <- unique(unlist(lapply(site_keys, function(keys) keys[duplicated(keys)]),
                                    use.names = FALSE))
    if (length(duplicate_keys)) {
      warnings <- c(warnings, paste0(
        "Cross-tab strata duplicated within a server are unavailable in the pool; ",
        "separately released slices have no exact combination rule."))
      all_levels <- setdiff(all_levels, duplicate_keys)
    }
    if (!length(all_levels)) return(list(result = NULL, warnings = warnings))
    pooled_strata <- list()
    labels <- character()
    for (lv in all_levels) {
      slices <- lapply(seq_along(strat_sites), function(i) {
        at <- match(lv, site_keys[[i]])
        if (is.na(at)) NULL else strat_sites[[i]]$strata[[at]]
      })
      names(slices) <- names(strat_sites)
      po <- .pool_crosstab_slice(slices, policy)
      pooled_strata[lv] <- list(po$result)
      first <- which(vapply(site_keys, function(keys) lv %in% keys, logical(1)))[[1L]]
      labels <- c(labels, names(strat_sites[[first]]$strata)[match(lv, site_keys[[first]])])
      warnings <- c(warnings, po$warnings)
    }
    duplicate <- duplicated(labels) | duplicated(labels, fromLast = TRUE)
    labels[duplicate] <- paste0(labels[duplicate], " [", all_levels[duplicate], "]")
    names(pooled_strata) <- labels
    return(list(
      result = list(stratified = TRUE, stratify_by = stratify_by,
                    strata_keys = all_levels, strata = pooled_strata),
      warnings = warnings))
  }
  .pool_crosstab_slice(per_site, policy)
}

#' Pool a single (unstratified) set of cross-tab slices
#' @keywords internal
.pool_crosstab_slice <- function(slices, policy = "strict") {
  policy <- match.arg(policy, c("strict", "pooled_only_ok"))
  warnings <- character(0)

  valid <- list()
  for (srv in names(slices)) {
    s <- slices[[srv]]
    if (is.list(s) && is.matrix(s$counts) && length(s$counts) > 0) {
      valid[[srv]] <- s
    } else {
      # A fully suppressed / empty slice (suppressed = TRUE, 0x0 matrix).
      if (policy == "strict") {
        return(list(
          result = NULL,
          warnings = paste0("Strict pooling failed: cross-tab suppressed or ",
                            "empty on server ", srv)))
      }
      warnings <- c(warnings, paste0("Dropped server with empty cross-tab: ", srv))
    }
  }

  if (length(valid) == 0) {
    return(list(result = NULL,
                warnings = c(warnings, "No valid cross-tab data to pool")))
  }

  # Match identities independently of vocabulary wording. Legacy replies lack
  # explicit keys and retain their labelled-axis matching behaviour.
  keys_for <- function(s, axis) {
    keys <- s[[paste0(axis, "_keys")]] %||%
      if (axis == "row") rownames(s$counts) else colnames(s$counts)
    if (grepl("(^|_)concept_id$", s[[paste0(axis, "_col")]] %||% ""))
      .conceptIdKey(keys) else as.character(keys)
  }
  site_rows <- lapply(valid, keys_for, axis = "row")
  site_cols <- lapply(valid, keys_for, axis = "col")
  if (any(vapply(seq_along(valid), function(i) {
    length(site_rows[[i]]) != nrow(valid[[i]]$counts) || anyDuplicated(site_rows[[i]]) > 0L ||
      length(site_cols[[i]]) != ncol(valid[[i]]$counts) || anyDuplicated(site_cols[[i]]) > 0L
  }, logical(1)))) return(list(result = NULL,
    warnings = "Cross-tab axis identities are incomplete or duplicated."))
  row_keys <- unique(unlist(site_rows, use.names = FALSE))
  col_keys <- unique(unlist(site_cols, use.names = FALSE))
  labels_for <- function(keys, site_keys, axis) {
    labels <- vapply(keys, function(key) {
      candidates <- unlist(lapply(seq_along(valid), function(i) {
        at <- match(key, site_keys[[i]])
        if (is.na(at)) return(NULL)
        labels <- if (axis == "row") rownames(valid[[i]]$counts) else colnames(valid[[i]]$counts)
        label <- labels[[at]]
        if (.conceptIdKey(label) == key) key else label
      }), use.names = FALSE)
      named <- candidates[!is.na(candidates) & nzchar(candidates) & candidates != key]
      if (length(named)) named[[1L]] else key
    }, "")
    duplicate <- duplicated(labels) | duplicated(labels, fromLast = TRUE)
    labels[duplicate] <- paste0(labels[duplicate], " [", keys[duplicate], "]")
    unname(labels)
  }
  row_labels <- labels_for(row_keys, site_rows, "row")
  col_labels <- labels_for(col_keys, site_cols, "col")

  n_sites <- length(valid)
  pooled <- matrix(0, nrow = length(row_keys), ncol = length(col_keys),
                   dimnames = list(row_keys, col_keys))
  # Track per-cell coverage: a cell must be present and non-NA on EVERY site.
  present <- matrix(0L, nrow = length(row_keys), ncol = length(col_keys),
                    dimnames = list(row_keys, col_keys))

  for (index in seq_along(valid)) {
    M <- valid[[index]]$counts
    ri <- match(site_rows[[index]], row_keys)
    ci <- match(site_cols[[index]], col_keys)
    for (i in seq_along(ri)) {
      for (j in seq_along(ci)) {
        v <- M[i, j]
        if (!is.na(v)) {
          pooled[ri[i], ci[j]] <- pooled[ri[i], ci[j]] + as.numeric(v)
          present[ri[i], ci[j]] <- present[ri[i], ci[j]] + 1L
        }
      }
    }
  }

  # Fail-closed: any cell not present-and-visible on all sites is suppressed.
  suppressed <- present < n_sites
  pooled[suppressed] <- NA_real_

  # Axis metadata: identical on every contributing site, else NA with a reason.
  axis <- list()
  for (field in c("row_col", "col_col", "count_mode")) {
    values <- unique(unlist(lapply(valid, `[[`, field), use.names = FALSE))
    if (length(values) == 1L) {
      axis[[field]] <- values
    } else if (length(values) > 1L) {
      axis[[field]] <- NA_character_
      warnings <- c(warnings, paste0("Cross-tab ", field,
                                     " differs across servers."))
    }
  }

  dimnames(pooled) <- list(row_labels, col_labels)
  list(
    result = c(axis, list(row_levels = row_labels, col_levels = col_labels,
                          row_keys = row_keys, col_keys = col_keys,
                          counts = pooled, suppressed = any(suppressed))),
    warnings = warnings)
}

# Every server answered with an empty frame: the union is empty, not unknown.
.empty_metadata_union <- function(per_site) {
  frames <- Filter(is.data.frame, per_site)
  if (length(per_site) == 0L || length(frames) != length(per_site)) {
    return(NULL)
  }
  out <- .bind_result_frames(lapply(frames, function(x) x[0, , drop = FALSE]))
  rownames(out) <- NULL
  out
}

#' Pool vocabulary / concept METADATA rows across servers (de-duplicated union)
#'
#' Concept metadata (ids, names, domains, descendants, expansions) is shared
#' vocabulary: identical across sites and non-disclosive (it carries no patient
#' counts), so the pooled view is the row-wise union de-duplicated to a single
#' clean answer. Per-site frames remain available on the result for inspecting
#' any cross-site vocabulary differences. A partial server response returns
#' NULL instead of presenting an incomplete union as federation-wide. Returns
#' NULL when no site had data.
#' @param per_site Named list of per-server data frames.
#' @return A de-duplicated data frame, or NULL.
#' @keywords internal
.pool_concept_metadata <- function(per_site) {
  if (length(attr(per_site, "ds_errors")) > 0L) return(NULL)
  if (!all(vapply(per_site, is.data.frame, logical(1)))) return(NULL)
  dfs <- Filter(function(d) is.data.frame(d) && nrow(d) > 0, per_site)
  if (length(dfs) == 0) return(.empty_metadata_union(per_site))
  combined <- .bind_result_frames(.canonical_vocab_result(Filter(is.data.frame, per_site)))
  combined <- unique(combined)
  rownames(combined) <- NULL
  combined
}
