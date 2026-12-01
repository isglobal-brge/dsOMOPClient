test_that("offline guidance covers every registered pooling and bounded-statistic route", {
  local_mocked_bindings(.ds_safe_aggregate = function(...) stop("unexpected server call"))
  guide <- ds.omop.routes()
  expect_s3_class(guide, "omop_routes")
  expect_true(all(names(.pooling_methods) %in% guide$id))
  expect_true(all(paste0("bounded_", .DP_STATISTICS) %in% guide$id))
  expect_false(anyDuplicated(guide$id) > 0L)
  expect_false(any(guide$question == "unknown"))
  expect_true(all(guide$route %in% names(.omop_route_labels)))
  expect_true(all(nzchar(guide$why) & nzchar(guide$when)))
  for (id in names(.pooling_methods)) {
    row <- guide[guide$id == id, ]
    expect_identical(row$pooling, unname(.pooling_methods[[id]][["method"]]))
    expect_true(exists(row$api, envir = asNamespace("dsOMOPClient"), mode = "function"))
  }
  expect_match(ds.omop.routes("models")$why, "method's own disclosure checks")
  expect_match(ds.omop.routes("longitudinal")$why, "persons, not visits")
  expect_true(all(ds.omop.routes("crosstabs")$route == "small_cell_suppression"))
  text <- capture.output(print.omop_routes(guide))
  expect_lte(length(text), 13L)
  expect_error(ds.omop.routes("imaginary"), "arg")
  expect_error(ds.omop.routes(scoped = NA), "scoped")
})

.route_test_meta <- function(mode = "auto", fixed = TRUE, mixed = FALSE,
                             mechanism = TRUE, always = FALSE, compat = FALSE) {
  list(name = "dsomop:example", route_guidance = list(version = 1L,
    mode = mode, entry_mode = "aggregate", accepts_cohort = TRUE,
    accepts_tables = TRUE, requires_cohort = FALSE, contract = list(
      name = "dsomop:example", class = "C7", has_mechanism = mechanism,
      fixed_basis = fixed, mixed = mixed, protected_always = always,
      standard_compat = compat,
      masked_always = "secret_moment", masked_scoped = "exact_quantile")))
}

test_that("current catalogue mode and contract determine conditional protection", {
  guide <- function(meta, scoped = FALSE) .omop_route_analysis(meta, scoped, "site")
  fixed <- guide(.route_test_meta())
  expect_identical(fixed$route, c("deterministic_dp", "small_cell_suppression"))
  expect_match(fixed$why[[1L]], "excludes exact admission gates")
  scoped <- guide(.route_test_meta(), TRUE)
  expect_identical(scoped$route, c("deterministic_noise", "small_cell_suppression"))
  expect_match(scoped$why[[1L]], "no formal mechanism epsilon or delta")
  expect_match(scoped$why[[2L]], "exact_quantile")
  expect_identical(guide(.route_test_meta(mode = "standard"))$route, "small_cell_suppression")
  compat <- guide(.route_test_meta(mode = "standard", fixed = FALSE, compat = TRUE))
  expect_identical(compat$route, c("mixed_protection", "small_cell_suppression"))
  expect_match(compat$why[[1L]], "not formal DP")
  expect_identical(guide(.route_test_meta(mode = "dp"), TRUE)$route, "refusal")
  expect_identical(guide(.route_test_meta(mode = "dp", mixed = TRUE))$route, "refusal")
  expect_identical(guide(.route_test_meta(mode = "dp", mechanism = FALSE))$route, "refusal")
  expect_identical(guide(.route_test_meta(mode = "dp"))$route, c("deterministic_dp", "refusal"))
  expect_identical(guide(.route_test_meta(always = TRUE))$route, c("deterministic_dp", "refusal"))
  expect_identical(guide(.route_test_meta(fixed = FALSE, mixed = TRUE))$route,
    c("mixed_protection", "small_cell_suppression"))
  meta <- .route_test_meta(); meta$route_guidance$contract <- NULL
  expect_identical(guide(meta)$route, "small_cell_suppression")
  meta$route_guidance$mode <- "dp"
  expect_identical(guide(meta)$route, "refusal")
  meta$route_guidance$entry_mode <- "assign"
  expect_identical(guide(meta)$route, "release_gate")
  meta$route_guidance$requires_cohort <- TRUE
  expect_identical(guide(meta)$route, "refusal")
  meta$route_guidance$requires_cohort <- FALSE
  meta$route_guidance$accepts_cohort <- meta$route_guidance$accepts_tables <- FALSE
  expect_identical(guide(meta, TRUE)$route, "refusal")
})

test_that("missing or unknown route metadata never becomes an inferred guarantee", {
  candidates <- list(NULL, list(), list(route_guidance = list(version = 1L)),
    list(route_guidance = list(version = "one")), .route_test_meta(mode = "future"))
  invalid <- .route_test_meta(); invalid$route_guidance$contract$fixed_basis <- NULL
  candidates <- c(candidates, list(invalid))
  for (meta in candidates) {
    expect_identical(.omop_route_analysis(meta, FALSE, "old")$route, "refusal")
  }
  local_mocked_bindings(.get_session = function(...) list(res_symbol = "resource"),
    .resolve_datasources = function(...) list(site1 = NULL, site2 = NULL, site3 = NULL),
    .ds_safe_aggregate = function(datasources, expr) {
      expect_identical(expr, call("omopAnalysisGetDS", "resource", "example", route_guidance = TRUE))
      structure(list(site1 = .route_test_meta(), site2 = .route_test_meta(mode = "dp")),
        ds_errors = list(site3 = "metadata unavailable"))
    })
  out <- ds.omop.routes(analysis = "example", scoped = TRUE)
  expect_identical(out$route[out$server == "site1"], c("deterministic_noise", "small_cell_suppression"))
  expect_identical(out$route[out$server == "site2"], "refusal")
  expect_identical(out$route[out$server == "site3"], "refusal")
  expect_match(paste(capture.output(print.omop_routes(out)), collapse = "\n"), "site3: refusal")
  expect_error(ds.omop.routes("counts", analysis = "example"), "ohdsi")
})
