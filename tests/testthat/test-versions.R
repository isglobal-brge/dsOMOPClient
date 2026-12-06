# Versions, server readiness and readable server errors (2.10.1)

# One row per published method, in the DSI contract the client verifies.
.published_inventory <- function(server, names, version, package = "dsOMOP",
                                 type = "aggregate") {
  if (length(names) == 0L) {
    return(data.frame(server = character(0), name = character(0),
                      type = character(0), class = character(0),
                      value = character(0), package = character(0),
                      version = character(0), stringsAsFactors = FALSE))
  }
  data.frame(server = server, name = names, type = type, class = "function",
             value = paste0(package, "::", names), package = package,
             version = version, stringsAsFactors = FALSE)
}

.mock_server <- function(published_version, ping_version = published_version,
                         drop = character(0), legacy = FALSE) {
  aggregate <- setdiff(dsOMOPClient:::.DSOMOP_SERVER_METHODS$aggregate, drop)
  assign <- setdiff(dsOMOPClient:::.DSOMOP_SERVER_METHODS$assign, drop)
  if (legacy) {
    aggregate <- character(0)
    assign <- "getOMOPCDMTableDS"
  }
  testthat::local_mocked_bindings(
    datashield.methods = function(conns, type = "aggregate") {
      .published_inventory(names(conns), if (type == "aggregate") aggregate else assign,
                           published_version, type = type)
    },
    datashield.aggregate = function(conns, expr, error = NULL, ...) {
      server <- names(conns)
      if (!"omopPingDS" %in% c(aggregate)) {
        message <- paste0("[Client error: (400) Bad Request] No such DataSHIELD ",
                          "'AGGREGATE' method with name: omopPingDS")
        if (is.function(error)) error(server, message)
        stop("There are some DataSHIELD errors, list them with datashield.errors()",
             call. = FALSE)
      }
      stats::setNames(list(list(alive = TRUE, version = ping_version)), server)
    },
    .package = "DSI",
    .env = parent.frame()
  )
}

test_that("the client lists exactly the server methods its code calls", {
  r_dir <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(r_dir), "package sources are not available")
  named <- unlist(lapply(list.files(r_dir, "\\.R$", full.names = TRUE), function(f) {
    pd <- utils::getParseData(parse(f, keep.source = TRUE))
    gsub("[\"']", "", pd$text[pd$token %in% c("STR_CONST", "SYMBOL", "SYMBOL_FUNCTION_CALL") &
                                grepl("^[\"']?omop[A-Za-z0-9]*DS[\"']?$", pd$text)])
  }))
  listed <- unlist(dsOMOPClient:::.DSOMOP_SERVER_METHODS, use.names = FALSE)
  expect_setequal(setdiff(unique(named), listed), character(0))
  expect_setequal(listed, unique(named))
  expect_length(intersect(dsOMOPClient:::.DSOMOP_SERVER_METHODS$aggregate,
                          dsOMOPClient:::.DSOMOP_SERVER_METHODS$assign), 0L)
})

test_that("ds.omop.client.version reports the installed client", {
  expect_identical(ds.omop.client.version(),
                   as.character(utils::packageVersion("dsOMOPClient")))
})

test_that("server errors are reported by their own cause", {
  ssl <- paste0(
    "Command 'omopInitDS(\"dsO.6AvjEF\", cdm_schema = NULL, vocab_schema = NULL, \n",
    "    results_schema = NULL, temp_schema = NULL)' failed on 'site_a': Error ",
    "while evaluating 'is.null(base::assign('omop', value={dsOMOP::omopInitDS(",
    "\"dsO.6AvjEF\", cdm_schema = NULL)}))' -> Error : connection to server at ",
    "\"broadsea-atlasdb\" (172.20.0.3), port 5432 failed: server does not support ",
    "SSL, but SSL was required\n\n"
  )
  expect_identical(
    dsOMOPClient:::.ds_error_core(ssl),
    paste0("connection to server at \"broadsea-atlasdb\" (172.20.0.3), port ",
           "5432 failed: server does not support SSL, but SSL was required")
  )

  missing <- paste0("[Client error: (400) Bad Request] No such DataSHIELD ",
                    "'ASSIGN' method with name: omopInitDS")
  expect_identical(dsOMOPClient:::.ds_error_core(missing), missing)
  detail <- dsOMOPClient:::.ds_failure_detail(list(site_a = missing))
  expect_match(detail, "^site_a: \\[Client error")
  expect_match(detail, "does not publish dsOMOP's omopInitDS")
  expect_match(detail, "Packages > dsOMOP > Publish")
  expect_null(dsOMOPClient:::.ds_failure_hint("timeout"))
})

test_that("ds.omop.server.version says when a server is ready", {
  version <- ds.omop.client.version()
  .mock_server(version)
  v <- ds.omop.server.version(list(site = "FAKE"))
  expect_identical(v$server, "site")
  expect_identical(v$published, version)
  expect_identical(v$running, version)
  expect_identical(v$missing, "")
  expect_true(v$ready)
  expect_identical(attr(v, "client"), ds.omop.client.version())
})

test_that("ds.omop.server.version explains a profile left on dsOMOP 1.x", {
  .mock_server("1.1.1", legacy = TRUE)
  v <- ds.omop.server.version(list(site_a = "FAKE"))
  expect_false(v$ready)
  expect_true(is.na(v$running))
  expect_match(v$advice, "methods of dsOMOP 1.1.1")
  expect_match(v$advice, "Publish")
})

test_that("ds.omop.server.version explains an upgrade that was not published", {
  .mock_server("2.5.1", ping_version = "2.10.1")
  v <- ds.omop.server.version(list(site = "FAKE"))
  expect_false(v$ready)
  expect_match(v$advice, "dsOMOP 2.10.1 is installed but the profile publishes the methods of 2.5.1")
})


test_that("protocol advice distinguishes a current partial profile from an old installation", {
  .mock_server("2.10.4", drop = dsOMOPClient:::.DSOMOP_PROTOCOL_METHODS)
  current <- ds.omop.server.version(list(site = "FAKE"))
  expect_false(current$ready)
  expect_match(current$advice, "dsOMOP 2.10.4 is installed but the profile lacks publication protocol")
  expect_match(current$advice, "publishes dsOMOP's settings again")
  expect_false(grepl("predates|installs dsOMOP", current$advice))

  .mock_server("2.10.1", ping_version = "2.10.2",
               drop = dsOMOPClient:::.DSOMOP_PROTOCOL_METHODS)
  old <- ds.omop.server.version(list(site = "FAKE"))
  expect_match(old$advice, "dsOMOP 2.10.2 is installed but predates")
  expect_match(old$advice, "installs dsOMOP 2.10.3 or later.*publishes its settings")

  .mock_server("2.10.2", ping_version = NA_character_,
               drop = dsOMOPClient:::.DSOMOP_PROTOCOL_METHODS)
  unknown <- ds.omop.server.version(list(site = "FAKE"))
  expect_match(unknown$advice, "installed dsOMOP version could not be verified")
  expect_match(unknown$advice, "checks that dsOMOP 2.10.3 or later is installed")
  expect_false(grepl("predates", unknown$advice))
})

test_that("recipe-language diagnostics report advertised capabilities independently of readiness", {
  conns <- list(stale = "S", empty = "E", disconnected = "D")
  inv <- .current_published_methods(conns)
  inv$stale$aggregate <- setdiff(inv$stale$aggregate, dsOMOPClient:::.DSOMOP_PROTOCOL_METHODS)
  caps <- list(stale = .caps(), empty = .caps(ops = character(0)))
  testthat::local_mocked_bindings(
    .dsomop_published_methods = function(...) inv,
    .ds_safe_aggregate = function(...) stats::setNames(rep(list(list(version = "2.10.6")), 3L),
                                                       names(conns)),
    ds.omop.client.version = function() "2.10.6",
    .get_session = function(...) list(conns = conns[c("stale", "empty")], capabilities = caps),
    .package = "dsOMOPClient")
  got <- ds.omop.server.version(conns)
  expect_identical(got$ready, c(FALSE, TRUE, TRUE))
  expect_identical(got$recipe_language[[1L]], caps$stale$recipe_language)
  expect_identical(got$recipe_language[[2L]], caps$empty$recipe_language)
  expect_identical(got$recipe_language[[3L]], "not connected")
  expect_length(got$recipe_language[[2L]]$operations, 0L)
  expect_identical(got$recipe_language[[1L]]$dialect, list(family = "sqlite"))
})

test_that("ds.omop.connect stops before assigning anything when dsOMOP is not published", {
  assigned <- FALSE
  testthat::local_mocked_bindings(
    datashield.methods = function(conns, type = "aggregate") {
      # The profile publishes dsBase and the methods of dsOMOP 1.1.1.
      if (type == "aggregate") {
        .published_inventory(names(conns), "meanDS", "6.3.5", package = "dsBase")
      } else {
        .published_inventory(names(conns), "getOMOPCDMTableDS", "1.1.1",
                             type = "assign")
      }
    },
    datashield.symbols = function(conns, ...) stats::setNames(list(character(0)), names(conns)),
    datashield.aggregate = function(conns, expr, error = NULL, ...) {
      message <- paste0("[Client error: (400) Bad Request] No such DataSHIELD ",
                        "'AGGREGATE' method with name: omopPingDS")
      if (is.function(error)) error(names(conns), message)
      stop("There are some DataSHIELD errors, list them with datashield.errors()",
           call. = FALSE)
    },
    datashield.assign.resource = function(...) {
      assigned <<- TRUE
      invisible(NULL)
    },
    .package = "DSI"
  )
  expect_error(
    ds.omop.connect(resource = "project.omop", symbol = "not_ready",
                    conns = list(site_a = "FAKE")),
    "dsOMOP is not ready on site_a:\nsite_a: \\[Client error: \\(400\\) Bad Request\\] No such DataSHIELD 'AGGREGATE' method with name: omopPingDS The server's DataSHIELD profile does not publish dsOMOP's omopPingDS"
  )
  expect_false(assigned)
})


test_that("2.10.3 upgrade with a stale 2.10.2 profile asks for publication", {
  .mock_server("2.10.2", ping_version = "2.10.3",
               drop = .DSOMOP_PROTOCOL_METHODS)
  v <- ds.omop.server.version(list(site = "FAKE"))
  expect_false(v$ready)
  expect_match(v$advice, "2.10.3 is installed but the profile publishes")
  expect_match(v$advice, "Publish")
  expect_false(grepl("predates|cannot add|2.10.4", v$advice))
})


test_that("the current server profile is ready without closed retrieval methods", {
  for (pkg in c("dsOMOP", "DSLite", "DSI")) skip_if_not_installed(pkg)
  config <- DSLite::defaultDSConfiguration(include = "dsOMOP")
  server <- DSLite::newDSLiteServer(config = config)
  name <- "current_profile_readiness"
  assign(name, server, globalenv())
  withr::defer(rm(list = name, envir = globalenv()))
  login <- DSI::newDSLoginBuilder()
  login$append(server = "current", url = name, driver = "DSLiteDriver")
  conns <- DSI::datashield.login(login$build(), assign = FALSE)
  withr::defer(DSI::datashield.logout(conns))
  result <- ds.omop.server.version(datasources = conns)
  expect_true(result$ready)
  expect_identical(result$missing, "")
  expect_identical(result$advice, "")
})


test_that("disclosure regression: pre-2.11.3 servers receive the security upgrade notice", {
  expect_length(.dsomop_unpatched_server_warnings(c(current="2.11.3",newer="2.12.0",unknown=NA_character_)),0L)
  warnings <- .dsomop_unpatched_server_warnings(c(verified="2.11.2",partial="2.11.1",previous="2.11.0",legacy="2.10.3"))
  expect_length(warnings,4L)
  expect_true(all(grepl("upgrade the server to dsOMOP 2.11.3",warnings,fixed=TRUE)))
  expect_match(.omop_route_analysis(list(),TRUE,"site")$why,"2.11.3",fixed=TRUE)
})
