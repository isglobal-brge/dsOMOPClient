test_that("offline routes cover every typed summary", {
  guide <- ds.omop.routes()
  expect_true(all(paste0("summary_", .SUMMARY_STATISTICS) %in% guide$id))
  expect_true(all(guide$route %in% c("small_cell_suppression", "catalogue_contract", "release_gate", "metadata", "refusal")))
})
test_that("server declarations require a scope when the entry does", {
  meta <- list(name = "example", route_guidance = list(version = 2L,
    entry_mode = "aggregate", requires_cohort = TRUE, disclosure = list(rationale = "person support")))
  expect_identical(.omop_route_analysis(meta, FALSE, "site")$route, "refusal")
  expect_identical(.omop_route_analysis(meta, TRUE, "site")$route, "small_cell_suppression")
  expect_identical(.omop_route_analysis(list(), TRUE, "site")$route, "refusal")
})
