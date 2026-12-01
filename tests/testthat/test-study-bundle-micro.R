test_that("study bundles round trip custom templates, parameters and semantic digests locally", {
  template <- recipe_library_instantiate("demographics.baseline")
  template <- recipe_add_variable(template, omop_variable("visits", event = omop_event("visit_occurrence"), reducer = omop_reduce("count")))
  recipe <- recipe_bind(template, index = omop_event("visit_occurrence", 9201L))
  settings <- list(days = c(30L, 90L), scale = 0.12345678901234567,
    label = "study", origin = c(index = as.Date("2020-01-01")), index = omop_event("visit_occurrence", 9201L))
  bundle <- recipe_study_bundle(list(main = recipe), list(custom = template), settings, "Example")
  file <- tempfile(fileext = ".json"); on.exit(unlink(file))
  local_mocked_bindings(datashield.aggregate = function(...) stop("network"),
    datashield.assign.expr = function(...) stop("network"), .package = "DSI")
  recipe_study_save(bundle, file)
  loaded <- recipe_study_load(file)
  expect_identical(.studyPlanDigest(loaded$recipes$main), .studyPlanDigest(recipe))
  expect_identical(.studyPlanDigest(loaded$templates$custom), NULL)
  expect_identical(loaded$parameters, settings)
  expect_identical(.jcsCanonical(loaded$templates$custom$meta$recipe_library),
    .jcsCanonical(template$meta$recipe_library))
  expect_output(print.omop_study_bundle(loaded), "1 recipe.*1 template")
  expect_error(recipe_study_bundle(list(result = structure(list(), class = "dsomop_result"))), "omop_recipe")
  expect_error(recipe_study_bundle(parameters = list(data = data.frame(x = 1))), "not results")
  expect_error(recipe_study_bundle(parameters = list(code = function() 1)), "executable R")
  expect_error(recipe_study_bundle(parameters = list(day = as.Date(NA))), "finite dates")
})

test_that("study bundle tampering and incompatible versions are explicit", {
  recipe <- omop_recipe(variables = list(age = omop_age()))
  bundle <- recipe_study_bundle(list(main = recipe))
  file <- tempfile(fileext = ".json"); on.exit(unlink(file))
  recipe_study_save(bundle, file)
  original <- jsonlite::fromJSON(file, simplifyVector = FALSE)
  write <- function(envelope) writeLines(.ds_json_lossless(envelope), file)
  tampered <- original; tampered$sha256 <- paste(rep("0", 64), collapse = "")
  write(tampered)
  expect_error(recipe_study_load(file, "warn"), "payload digest mismatch")
  change <- function(f) {
    payload <- jsonlite::fromJSON(original$payload, simplifyVector = FALSE)
    payload <- f(payload)
    text <- .ds_json_lossless(payload)
    write(list(format = original$format, payload = text, sha256 = .studyHash(text)))
  }
  change(function(p) { p$recipes$main$sha256 <- "tampered"; p })
  expect_error(recipe_study_load(file), "recipe digest mismatch")
  change(function(p) { p$recipes$main$plan_sha256 <- "tampered"; p })
  expect_error(recipe_study_load(file), "plan digest mismatch")
  change(function(p) { p$client_version <- "0.0.0"; p })
  expect_error(recipe_study_load(file), "version mismatch.*client")
  expect_warning(loaded <- recipe_study_load(file, "warn"), "version mismatch")
  expect_s3_class(loaded, "omop_study_bundle")
  change(function(p) { p$format <- "dsomop-study-999"; p })
  expect_error(recipe_study_load(file), "unsupported format")
})

test_that("library versions and definition checksums are checked even for unbound custom templates", {
  template <- recipe_library_instantiate("demographics.baseline")
  file <- tempfile(fileext = ".json"); on.exit(unlink(file))
  template$meta$recipe_library[[1L]]$template_version <- "0.0.0"
  recipe_study_save(recipe_study_bundle(templates = list(baseline = template)), file)
  expect_error(recipe_study_load(file), "library.*not installed")
  expect_warning(recipe_study_load(file, "warn"), "library.*not installed")
  template$meta$recipe_library[[1L]]$template_version <- "1.1.0"
  template$meta$recipe_library[[1L]]$definition_checksum <- "changed"
  recipe_study_save(recipe_study_bundle(templates = list(baseline = template)), file)
  expect_error(recipe_study_load(file), "library definition checksum")
  expect_warning(recipe_study_load(file, "warn"), "library definition checksum")
})
