#' Run protected DataQualityDashboard-style checks
#'
#' Uses the existing analysis endpoint with pinned DQD 5.4 check IDs and
#' thresholds. Inspect the available selectors with
#' \code{ds.omop.analysis.get("dsomop:dqd.checks")}. Counts are banded and require
#' the server's minimum distinct-person support in both the violating and
#' complementary groups. Percent bounds and threshold decisions are computed
#' from those bands. Suppressed checks have no counts, percentages or decision.
#' Structural table/field presence is metadata. Missing schema and checks
#' without a person basis are explicitly marked. Individual failures and local
#' source values never leave the server. Results remain separate by site.
#' @param check_id One pinned DQD ID, or \code{"all"}.
#' @param table One lower-case CDM table, or \code{"all"}.
#' @param check One DQD check name (for example \code{"isRequired"}), or
#'   \code{"all"}.
#' @param symbol CDM handle symbol.
#' @param conns DataSHIELD connections.
#' @return A \code{dsomop_result} containing protected per-site check results.
#' @export
ds.omop.dqd <- function(check_id = "all", table = "all", check = "all",
                        symbol = "omop", conns = NULL) {
  ds.omop.analysis.run("dsomop:dqd.checks",
    params = list(check_id = check_id, table = table, check = check),
    type = "split", symbol = symbol, conns = conns)
}
