test_that("pinned PhenotypeLibrary IDs load through the checked Circe bridge", {
  source <- test_path("..", "fixtures", "phenotype-library")
  local_mocked_bindings(datashield.aggregate = function(...) stop("network"),
    datashield.assign.expr = function(...) stop("network"), .package = "DSI")
  recipe <- recipe_load_phenotype(304, source = source)
  expect_s3_class(recipe, "omop_recipe")
  expect_true("pl_304" %in% names(recipe$populations))
  expect_identical(recipe$outputs$pl_304$format, "membership")
  provenance <- recipe$meta$phenotype_library
  expect_identical(provenance$package_version, "3.37.0")
  expect_identical(provenance$commit, "40106e4e2892d883c208b9df10ad56711da3e21d")
  expect_identical(provenance$definitions[[1L]]$sha256,
    "d674337d7d26bbc5680487749189a3e603b3857272eaab857b2ba64133999bfa")
  expect_true(recipe_circe_check(recipe_export_circe(recipe, "pl_304"))$supported)
  expect_error(recipe_load_phenotype(999999, source), "not found")
  expect_error(recipe_load_phenotype(c(304, 304), source), "unique positive")
  expect_error(recipe_load_phenotype(304.5, source), "positive integer")
})

test_that("pinned PhenotypeLibrary hashes and missing JSON fail closed", {
  root <- withr::local_tempdir()
  source <- test_path("..", "fixtures", "phenotype-library")
  file.copy(file.path(source, c("manifest.json", "304.json")), root)
  writeLines("{}", file.path(root, "304.json"))
  expect_error(recipe_load_phenotype(304, root), "SHA-256 mismatch")
  unlink(file.path(root, "304.json"))
  expect_error(recipe_load_phenotype(304, root), "no Circe JSON")
  unlink(file.path(root, "manifest.json"))
  expect_error(recipe_load_phenotype(304, root), "requires manifest")
})

test_that("the installed-package layout is read without loading upstream R or SQL", {
  library <- withr::local_tempdir()
  root <- file.path(library, "PhenotypeLibrary")
  dir.create(file.path(root, "cohorts"), recursive = TRUE)
  writeLines(c("Package: PhenotypeLibrary", "Version: 3.37.0",
    "Title: Micro fixture", "Description: Installed layout fixture.",
    "License: Apache License 2.0"), file.path(root, "DESCRIPTION"))
  utils::write.csv(data.frame(cohortId = c(304L, 999L),
    cohortName = c("Neurofibromatosis type 1 (FP)", "SQL-only fixture")),
    file.path(root, "Cohorts.csv"), row.names = FALSE)
  file.copy(test_path("..", "fixtures", "phenotype-library", "304.json"),
            file.path(root, "cohorts", "304.json"))
  withr::local_libpaths(library, action = "prefix")
  recipe <- recipe_load_phenotype(304)
  expect_identical(recipe$meta$phenotype_library$source, "installed")
  expect_identical(recipe$meta$phenotype_library$package_version, "3.37.0")
  expect_error(recipe_load_phenotype(999), "SQL-only definitions")
  expect_error(recipe_load_phenotype(998), "not found")
  expect_false("PhenotypeLibrary" %in% loadedNamespaces())
})
