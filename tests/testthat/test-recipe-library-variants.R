# Four default-discovered files cover every boundary fixture within the local
# per-command limit. Explicit selectors retain the original one-file rerun.
.library_variant_test_partition(1L)

if (!nzchar(Sys.getenv("DSOMOP_LIBRARY_CASES", ""))) test_that("measurement variants pin one vocabulary-defined dense schema even without site events", {
  specs <- .library_variant_specs()
  parts <- lapply(1:4, .library_variant_partition, specs = specs)
  expect_length(specs, 109L)
  expect_identical(sort(unlist(lapply(parts, names), use.names = FALSE)), sort(names(specs)))
  expect_equal(lengths(parts), c(28L, 27L, 27L, 27L))
  expect_false(anyDuplicated(unlist(lapply(parts, names), use.names = FALSE)) > 0L)
  root <- dirname(.library_test_dir("panel.measurements"))
  schemas <- lapply(c("two_concepts", "empty", "unavailable"), function(case)
    .library_test_json(file.path(root, case, "schema.json")))
  expect_identical(schemas[[1]], schemas[[2]])
  expect_identical(schemas[[1]], schemas[[3]])
})
