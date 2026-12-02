# ds.omop.table() uses dsBaseClient >= 6.3.0's ds.table() with table.assign =
# FALSE: isDefined() calls exists, then ds.table() calls asFactorDS1 and tableDS.
# No dsBase assign methods or tableDS2 are used by Studio's factor views.
.studio_dsbase_status <- function(conns = NULL, symbol = "omop") {
  conns <- tryCatch(.resolve_datasources(conns, symbol = symbol), error = function(e) NULL)
  required <- c("exists", "asFactorDS1", "tableDS")
  stats::setNames(lapply(names(conns), function(site) {
    unknown <- list(available = NA, missing = character())
    # List each site separately: a denied listing must not hide other sites.
    methods <- tryCatch(DSI::datashield.methods(conns[site], type = "aggregate"),
      error = function(e) NULL, warning = function(w) NULL)
    if (!is.data.frame(methods) ||
        !all(c("server", "name", "type") %in% names(methods)) ||
        anyNA(methods[c("server", "name", "type")]) ||
        any(!nzchar(as.character(methods$name))) ||
        any(as.character(methods$type) != "aggregate") ||
        any(as.character(methods$server) != site)) return(unknown)
    missing <- setdiff(required, as.character(methods$name))
    list(available = !length(missing), missing = missing)
  }), names(conns))
}

.studio_dsbase_label <- function(status) {
  if (isTRUE(status$available)) return("Available")
  if (identical(status$available, FALSE))
    return(paste0("Unavailable: missing ", paste(status$missing, collapse = ", ")))
  "Unknown (method listing unavailable)"
}

.studio_dsbase_ui <- function(status) {
  shiny::tagList(
    .studio_blank("Published factor tables require dsBase methods on every selected site."),
    if (length(status)) .studio_table_ui(data.frame(Site = names(status),
      dsBase = vapply(status, .studio_dsbase_label, ""), row.names = NULL)) else
        .studio_blank("dsBase availability is unknown: no method listing is available."),
    if (any(vapply(status, function(x) identical(x$available, FALSE), logical(1))))
      .studio_blank("Ask the site administrator to enable the missing dsBase methods before loading a published factor table."))
}

.studio_require_dsbase <- function(status) {
  missing <- status[vapply(status, function(x) identical(x$available, FALSE), logical(1))]
  if (length(missing)) stop(
    "Published factor tables require dsBase methods on every selected site. Missing on ",
    paste(vapply(names(missing), function(site) paste0(site, " (",
      paste(missing[[site]]$missing, collapse = ", "), ")"), ""), collapse = "; "),
    ". Ask the site administrator to enable these methods, then load the results again.",
    call. = FALSE)
  invisible(NULL)
}
