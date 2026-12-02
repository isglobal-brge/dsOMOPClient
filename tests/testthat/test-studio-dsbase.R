test_that("Studio refuses missing dsBaseClient before creating the app", {
  local_mocked_bindings(
    .studio_has_package = function(pkg, version) pkg != "dsBaseClient",
    .studio_ui = function() stop("app must not open"), .package = "dsOMOPClient")
  for (run in c(TRUE, FALSE)) {
    error <- tryCatch(ds.omop.studio(run = run), error = identity)
    expect_s3_class(error, "error")
    expect_match(conditionMessage(error), "dsBaseClient (>= 6.3.0)", fixed = TRUE)
    expect_match(conditionMessage(error), 'install.packages("dsBaseClient")', fixed = TRUE)
  }
})

test_that("Studio loads dsBaseClient and checks its minimum version", {
  skip_if_not_installed("shiny", "1.8.0")
  skip_if_not_installed("bslib", "0.7.0")
  skip_if_not_installed("dsBaseClient", "6.3.0")
  expect_silent(.studio_dependencies())
  expect_true("dsBaseClient" %in% loadedNamespaces())
  expect_false("package:dsBaseClient" %in% search())
  expect_true(all(c("rvar", "cvar", "useNA", "report.chisq.tests", "datasources") %in%
    names(formals(dsBaseClient::ds.table))))
  local_mocked_bindings(packageVersion = function(pkg) package_version("6.2.0"),
    .package = "utils")
  expect_false(.studio_has_package("dsBaseClient", "6.3.0"))
  expect_error(.studio_dependencies(), 'dsBaseClient.*install.packages', fixed = FALSE)
})

.st_method_listing <- function(conns, type) {
  stopifnot(length(conns) == 1L, identical(type, "aggregate"))
  site <- names(conns)
  if (site == "restricted") stop("permission denied")
  names <- c("exists", "asFactorDS1", "tableDS")
  if (site == "missing") names <- setdiff(names, "tableDS")
  data.frame(server = site, name = names, type = type)
}

test_that("dsBase status lists methods separately and never probes server objects", {
  local_mocked_bindings(datashield.methods = .st_method_listing,
    datashield.aggregate = function(...) stop("must only list methods"),
    datashield.assign.expr = function(...) stop("must only list methods"), .package = "DSI")
  status <- .studio_dsbase_status(list(ready = "a", missing = "b", restricted = "c"))
  expect_identical(status$ready$available, TRUE)
  expect_identical(status$missing$available, FALSE)
  expect_identical(status$missing$missing, "tableDS")
  expect_identical(status$restricted$available, NA)
  expect_match(.studio_dsbase_label(status$restricted), "Unknown")
  expect_match(.studio_dsbase_label(status$missing), "Unavailable: missing tableDS", fixed = TRUE)
})

test_that("unreadable and malformed method listings are unknown, empty listings are missing", {
  listings <- list(NULL, list(name = "tableDS"), data.frame(name = "tableDS"),
    data.frame(server = "other", name = "tableDS", type = "aggregate"),
    data.frame(server = "site", name = NA_character_, type = "aggregate"),
    data.frame(server = "site", name = "tableDS", type = "assign"))
  for (listing in listings) {
    local_mocked_bindings(datashield.methods = function(...) listing, .package = "DSI")
    expect_identical(.studio_dsbase_status(list(site = "a"))$site$available, NA)
  }
  local_mocked_bindings(datashield.methods = function(...) {
    warning("permission denied")
  }, .package = "DSI")
  expect_silent(status <- .studio_dsbase_status(list(site = "a")))
  expect_identical(status$site$available, NA)
  local_mocked_bindings(datashield.methods = function(...)
    data.frame(server = character(), name = character(), type = character()), .package = "DSI")
  expect_identical(.studio_dsbase_status(list(site = "a"))$site$missing,
    c("exists", "asFactorDS1", "tableDS"))
})

test_that("Settings and Overview show dsBase availability at every selected site", {
  skip_if_not_installed("shiny")
  local_mocked_bindings(datashield.methods = .st_method_listing, .package = "DSI")
  conns <- list(ready = "a", missing = "b", restricted = "c")
  value <- list(ping = setNames(rep(list(list(alive = TRUE)), 3), names(conns)),
    capabilities = setNames(rep(list(list(dbms = "sqlite", total_persons = 100)), 3), names(conns)))
  calls <- .st_public(c("ds.omop.status", "ds.omop.disclosure.settings",
    "ds.omop.table.stats", "ds.omop.value.counts", "ds.omop.domain.coverage"), value)
  for (module in list(.studio_settings_server, .studio_overview_server)) {
    shiny::testServer(module, args = list(state = .studio_state(conns)), {
      session$setInputs(refresh = 1)
      html <- output$status$html
      for (label in c("ready", "missing", "restricted", "Available",
          "Unavailable: missing tableDS", "Unknown (method listing unavailable)"))
        expect_match(html, label, fixed = TRUE)
      expect_false(grepl("permission denied", html, fixed = TRUE))
      state$sites <- "ready"; session$flushReact()
      session$setInputs(refresh = 2)
      expect_false(grepl("Unavailable:|Unknown", output$status$html))
    })
  }
})

test_that("published views stop before calling when methods are missing, but allow unknown", {
  skip_if_not_installed("shiny")
  local_mocked_bindings(datashield.methods = .st_method_listing, .package = "DSI")
  calls <- .st_public("ds.omop.table", .st_result())
  state <- .studio_state(list(ready = "a", missing = "b", restricted = "c"))
  shiny::testServer(.studio_explore_server, args = list(state = state), {
    session$setInputs(view = "published", table = "D", column = "sex", column2 = "")
    expect_match(output$dsbase$html, "Unavailable: missing tableDS", fixed = TRUE)
    expect_length(calls$log, 0L)
    session$setInputs(run = 1)
    expect_length(calls$log, 0L)
    expect_match(result()$error, "Missing on missing (tableDS)", fixed = TRUE)
    expect_match(output$result$html, "site administrator", fixed = TRUE)
    state$sites <- c("ready", "restricted"); session$flushReact()
    session$setInputs(run = 2)
    expect_null(result()$error)
    expect_length(calls$log, 1L)
    expect_named(calls$log[[1]]$args$datasources, c("ready", "restricted"))
    expect_match(output$dsbase$html, "Unknown")
  })
})

test_that("DSLite without dsBase is detected even with dsBase installed locally", {
  skip_if_not_installed("DSLite")
  skip_if_not_installed("dsOMOP")
  skip_if_not_installed("dsBase")
  servers <- new.env(parent = emptyenv())
  servers$ready <- DSLite::newDSLiteServer(config =
    DSLite::defaultDSConfiguration(include = c("dsOMOP", "dsBase")))
  servers$missing <- DSLite::newDSLiteServer(config =
    DSLite::defaultDSConfiguration(include = "dsOMOP"))
  withr::local_options(list(datashield.env = servers))
  builder <- DSI::newDSLoginBuilder()
  for (site in c("ready", "missing")) builder$append(server = site, url = site, driver = "DSLiteDriver")
  conns <- DSI::datashield.login(builder$build(), assign = FALSE)
  withr::defer(DSI::datashield.logout(conns))
  status <- .studio_dsbase_status(conns)
  expect_identical(status$ready$available, TRUE)
  expect_identical(status$missing$available, FALSE)
  expect_true(all(c("asFactorDS1", "tableDS") %in% status$missing$missing))
  local_mocked_bindings(.get_session = function(symbol) {
    expect_identical(symbol, "study")
    list(conns = conns)
  }, .package = "dsOMOPClient")
  expect_identical(.studio_dsbase_status(symbol = "study"), status)
})
