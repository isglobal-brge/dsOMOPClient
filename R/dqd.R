#' Run DataQualityDashboard checks and display the network view
#'
#' Uses pinned check definitions and thresholds. Each centre releases its exact
#' two-cell result under nfilter.tab. Suppressed checks have no counts,
#' percentage or decision. The network view lists centres in each state and
#' labels the pooled violation share as partial when any centre did not release
#' the check. Pooling uses only the released counts.
#' @param check_id One pinned DQD ID, or \code{"all"}.
#' @param table One lower-case CDM table, or \code{"all"}.
#' @param check One DQD check name, or \code{"all"}.
#' @param symbol CDM handle symbol.
#' @param conns DataSHIELD connections.
#' @param type Result view: \code{"both"}, \code{"split"}, or \code{"combine"}.
#' @return A \code{dsomop_result} with per-site checks and a network view.
#' @export
ds.omop.dqd <- function(check_id = "all", table = "all", check = "all",
                        symbol = "omop", conns = NULL, type = "both") {
  ds.omop.analysis.run("dsomop:dqd.checks",
    params = list(check_id = check_id, table = table, check = check),
    type = type, symbol = symbol, conns = conns)
}

.pool_dqd_network <- function(per_site) {
  required <- c("check_id", "status", "decision", "violated", "compliant",
                "denominator", "percent", "threshold")
  if (!all(vapply(per_site, function(d) is.data.frame(d) &&
      all(required %in% names(d)) && !anyDuplicated(d$check_id), logical(1))))
    stop("Invalid DQD network response.", call. = FALSE)
  ids <- unique(unlist(lapply(per_site, `[[`, "check_id"), use.names = FALSE))
  rows <- lapply(ids, function(id) {
    records <- lapply(per_site, function(d) d[match(id, d$check_id), , drop = FALSE])
    present <- vapply(records, function(d) !is.na(d$check_id), logical(1))
    released <- vapply(records, function(d) isTRUE(d$status == "released") &&
      all(is.finite(c(d$violated, d$compliant, d$denominator))), logical(1))
    state <- vapply(records, function(d) {
      if (is.na(d$check_id)) return("not_served")
      if (isTRUE(d$status == "suppressed")) return("suppressed")
      if (d$status %in% c("released", "structural") && d$decision %in% c("pass", "fail"))
        return(d$decision)
      "not_served"
    }, character(1))
    sites <- function(which) paste(names(per_site)[which], collapse = ", ")
    template <- records[[which(present)[1L]]]
    out <- template[, intersect(c("check_id", "check_name", "category", "table", "field", "check_level", "threshold"), names(template)), drop = FALSE]
    out$n_pass <- sum(state == "pass"); out$n_fail <- sum(state == "fail")
    out$n_suppressed <- sum(state == "suppressed"); out$n_not_served <- sum(state == "not_served")
    out$pass_sites <- sites(state == "pass"); out$fail_sites <- sites(state == "fail")
    out$suppressed_sites <- sites(state == "suppressed"); out$not_served_sites <- sites(state == "not_served")
    out$pooled_sites <- sites(released)
    out$pooling_status <- if (all(released)) "complete" else if (any(released)) "partial" else "unavailable"
    out$pooled_violated <- if (any(released)) sum(vapply(records[released], `[[`, numeric(1), "violated")) else NA_real_
    out$pooled_denominator <- if (any(released)) sum(vapply(records[released], `[[`, numeric(1), "denominator")) else NA_real_
    out$pooled_percent <- if (!any(released)) NA_real_ else if (out$pooled_denominator == 0) 0 else
      100 * out$pooled_violated / out$pooled_denominator
    out
  })
  out <- if (length(rows)) do.call(rbind, rows) else data.frame()
  rownames(out) <- NULL
  list(result = out, warnings = if (nrow(out) && any(out$pooling_status == "partial"))
    "Partial DQD pooling: pooled_sites identifies the contributing centres for each check." else character())
}
