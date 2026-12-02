# Studio uses public client APIs and read-only DSI method listings. Nothing here
# inspects server objects, evaluates uploaded R, or calls server methods directly.

#' Launch OMOP Studio
#'
#' Explore protected OMOP summaries, browse concepts and the analysis catalog,
#' and build, exchange and execute language-2 recipes on existing DataSHIELD
#' connections. Initialise the OMOP resource with [ds.omop.connect()] first.
#'
#' Studio uses the same public client functions as an R analyst. Results retain
#' their per-site and pooled views, protection metadata and refusal messages.
#' Missing or suppressed releases are never replaced with zero. Executed data
#' stay on the servers; Studio displays the returned output handles and previews.
#'
#' Studio requires shiny, bslib and dsBaseClient (>= 6.3.0); install them with
#' `install.packages(c("shiny", "bslib", "dsBaseClient"))`. Published factor
#' tables also require dsBase methods on every selected server; Settings and
#' Overview report their availability. Closing Studio leaves the supplied
#' connections open. No credentials are stored by the app.
#'
#' @param conns Existing named DSI connections. `NULL` uses the connections of
#'   the OMOP session through the public readers. Explicit connections also
#'   enable the site selector in Settings.
#' @param symbol Name of the existing OMOP session, default `"omop"`.
#' @param launch.browser Whether to open a browser when running the app.
#' @param port Optional Shiny listening port; `NULL` lets Shiny choose.
#' @param run Run the app now. Set `FALSE` to return a Shiny app object for
#'   embedding or testing without contacting any servers.
#' @return A Shiny app object when `run = FALSE`; otherwise the result of
#'   [shiny::runApp()].
#' @md
#' @examples
#' \dontrun{
#' # conns is an existing named list of DSI connections.
#' ds.omop.connect("omop_resource", datasources = conns)
#' ds.omop.studio(conns)
#' app <- ds.omop.studio(conns, run = FALSE)
#' }
#' @export
ds.omop.studio <- function(conns = NULL, symbol = "omop",
                           launch.browser = interactive(), port = NULL,
                           run = TRUE) {
  .studio_dependencies()
  if (!is.null(conns) && (!is.list(conns) || !length(conns) ||
      is.null(names(conns)) || anyNA(names(conns)) ||
      any(!nzchar(names(conns))) || anyDuplicated(names(conns)))) {
    stop("conns must be a non-empty named list of existing DSI connections.",
         call. = FALSE)
  }
  if (!is.character(symbol) || length(symbol) != 1L || is.na(symbol) ||
      !grepl("^[A-Za-z][A-Za-z0-9._]*$", symbol)) {
    stop("symbol must name an existing OMOP session.", call. = FALSE)
  }
  if (!is.logical(run) || length(run) != 1L || is.na(run)) {
    stop("run must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(port) && (!is.numeric(port) || length(port) != 1L ||
      is.na(port) || port != trunc(port) || port < 1 || port > 65535)) {
    stop("port must be an integer between 1 and 65535.", call. = FALSE)
  }
  app <- shiny::shinyApp(.studio_ui(), .studio_server(conns, symbol))
  if (!run) return(app)
  shiny::runApp(app, launch.browser = launch.browser, port = port)
}

.studio_dependencies <- function() {
  required <- c(shiny = "1.8.0", bslib = "0.7.0", dsBaseClient = "6.3.0")
  missing <- names(required)[!vapply(names(required), function(pkg) {
    .studio_has_package(pkg, required[[pkg]])
  }, logical(1))]
  if (length(missing)) {
    packages <- paste(sprintf('"%s"', missing), collapse = ", ")
    if (length(missing) > 1L) packages <- paste0("c(", packages, ")")
    stop("OMOP Studio needs optional packages: ",
         paste(sprintf("%s (>= %s)", missing, required[missing]), collapse = ", "),
         ". Install or update them with install.packages(", packages, ").",
         call. = FALSE)
  }
}

.studio_has_package <- function(pkg, version) {
  requireNamespace(pkg, quietly = TRUE) && utils::packageVersion(pkg) >= version
}

.studio_ui <- function() {
  bslib::page_navbar(
    title = shiny::span("dsOMOP ", shiny::strong("Studio")),
    id = "studio_nav", fillable = FALSE,
    theme = bslib::bs_theme(version = 5, bg = "#f6f8fc", fg = "#1e293b",
      primary = "#2563eb", base_font = "system-ui, sans-serif"),
    header = shiny::tagList(shiny::tags$style(shiny::HTML(.studio_css())),
      shiny::div(class = "studio-intro",
        "Explore your federation. Build a reproducible study.",
        shiny::p("Only protected results returned by the public client functions are shown. ",
          "Unavailable values and omitted categories are never zeros."))),
    bslib::nav_panel("Overview", .studio_overview_ui("overview")),
    bslib::nav_panel("Explore", .studio_explore_ui("explore")),
    bslib::nav_panel("Concepts", .studio_concepts_ui("concepts")),
    bslib::nav_panel("Builder", .studio_build_ui("build")),
    bslib::nav_panel("Execute", .studio_execute_ui("execute")),
    bslib::nav_panel("Queries", .studio_queries_ui("queries")),
    bslib::nav_panel("OHDSI tools", .studio_ohdsi_ui("ohdsi")),
    bslib::nav_panel("Settings", .studio_settings_ui("settings"))
  )
}

.studio_state <- function(conns = NULL, symbol = "omop") {
  shiny::reactiveValues(conns = conns, symbol = symbol, sites = names(conns),
    recipe = omop_recipe(), concepts = character(), history = list())
}

.studio_server <- function(conns, symbol) {
  force(conns); force(symbol)
  function(input, output, session) {
    state <- .studio_state(conns, symbol)
    .studio_overview_server("overview", state)
    .studio_explore_server("explore", state)
    .studio_concepts_server("concepts", state)
    .studio_build_server("build", state)
    .studio_execute_server("execute", state)
    .studio_queries_server("queries", state)
    .studio_ohdsi_server("ohdsi", state)
    .studio_settings_server("settings", state)
  }
}

.studio_css <- function() {
  paste0(
    ".navbar{background:#102039!important}.navbar-brand,.navbar .nav-link{color:#e2e8f0!important}",
    ".navbar .nav-link.active{background:#2563eb;border-radius:.4rem}",
    ".studio-intro{padding:1.5rem 1rem .5rem;font-size:1.4rem;font-weight:650}",
    ".studio-intro p,.studio-note{font-size:.9rem;font-weight:400;color:#64748b}",
    ".card{border:1px solid #e2e8f0;border-radius:.75rem;margin-bottom:1rem}",
    ".card-header{font-weight:650;background:transparent}.card-body{min-width:0}",
    ".studio-sites{display:block}",
    ".studio-site{min-width:0;max-width:100%;border-left:3px solid #cbd5e1;padding:.6rem .8rem;margin:.5rem 0}",
    ".studio-site.pooled{border-color:#2563eb}.studio-site h5{font-size:1rem}",
    ".studio-table{font-size:.85rem;white-space:normal;width:100%;overflow-wrap:break-word}.studio-table th{color:#475569}.studio-table th,.studio-table td{padding:.4rem .55rem;vertical-align:top;min-width:5rem}.studio-kv th:first-child,.studio-kv td:first-child{width:24%;min-width:10rem}.studio-site>summary{font-weight:550}.studio-catalog{table-layout:fixed;overflow-wrap:anywhere}.studio-catalog th:nth-child(1){width:30%}.studio-catalog th:nth-child(2){width:45%}.studio-catalog th:nth-child(3){width:10%}.studio-catalog th:nth-child(4){width:15%}.studio-kv td{overflow-wrap:anywhere}",
    ".studio-missing{color:#9a3412;font-style:italic}.studio-error{color:#9f1239}",
    ".studio-controls{display:flex;gap:1rem;flex-wrap:wrap;align-items:end;margin-bottom:1rem}",
    ".studio-controls .form-group{min-width:180px;max-width:100%;flex:1 1 220px}.studio-controls .shiny-input-container{width:auto}.studio-controls .selectize-control{min-width:0}.selectize-input{overflow-wrap:anywhere}.selectize-input.items{display:flex;flex-wrap:wrap;gap:.2rem}.selectize-input .item{max-width:100%;white-space:normal;overflow-wrap:anywhere}.selectize-dropdown .option{white-space:normal;overflow-wrap:anywhere}.studio-scroll{overflow:auto;max-width:100%}.studio-scroll-long{max-height:34rem}.studio-controls .studio-wide{flex:2 1 480px;min-width:0}",
    ".studio-code,textarea{font-family:ui-monospace,monospace;font-size:.85rem}",
    ".studio-node{padding:.5rem;border:1px solid #cbd5e1;border-radius:.4rem;margin:.5rem 0}",
    "details{margin:.25rem 0}details.studio-site{padding:.3rem .8rem}summary{cursor:pointer}pre{white-space:pre-wrap;overflow-wrap:anywhere}"
  )
}
