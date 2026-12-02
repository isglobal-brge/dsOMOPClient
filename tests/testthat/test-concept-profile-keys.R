test_that("concept value counts pool integer and REAL keys without weakening coverage", {
  a <- data.frame(value = "8532", n = 20, n_persons = 15, concept_name = "FEMALE")
  b <- data.frame(value = "8532.0", n = 30, n_persons = 25, concept_name = "FEMALE")
  result <- .pool_result(list(a = a, b = b), "value_counts")$result
  expect_identical(result$value, "8532")
  expect_equal(result$n, 50)
  expect_equal(result$n_persons, 40)
  expect_identical(result$concept_name, "FEMALE")
  absent <- .pool_result(list(a = a, b = b[0, ]), "value_counts")$result
  expect_null(absent)
  b$n_persons <- NA_real_
  hidden <- .pool_result(list(a = a, b = b), "value_counts")$result
  expect_true(is.na(hidden$n_persons))
})

test_that("numeric concept identities pool while ordinary text categories stay distinct", {
  a <- data.frame(concept_id = 1e7, n_persons = 20, n_records = 25)
  b <- data.frame(concept_id = "10000000.0", n_persons = 30, n_records = 35)
  result <- .pool_result(list(a = a, b = b), "concept_prevalence")$result
  expect_equal(result$n_persons, 50)
  expect_equal(result$n_records, 60)
  ordinary <- data.frame(value = c("01", "1"), n = c(10, 20))
  pooled <- .pool_result(list(a = ordinary, b = ordinary), "value_counts")$result
  expect_setequal(pooled$value, c("01", "1"))
  expect_equal(pooled$n[match(c("01", "1"), pooled$value)], c(20, 40))
})

.profile_key_slice <- function(real = FALSE, label = "FEMALE") list(
  row_col = "gender_concept_id", col_col = "race_concept_id", count_mode = "persons",
  row_keys = if (real) c("8507.0", "8532.0") else c("8507", "8532"),
  col_keys = if (real) c("8516.0", "8527.0") else c("8516", "8527"),
  row_levels = c("MALE", label), col_levels = c("Black or African American", "White"),
  counts = matrix(c(10, 20, 30, NA), 2, 2,
    dimnames = list(c("MALE", label), c("Black or African American", "White"))))

test_that("cross-tab pooling uses canonical IDs rather than vocabulary wording", {
  result <- .pool_crosstab(list(a = .profile_key_slice(), b = .profile_key_slice(TRUE, "Female")))$result
  expect_identical(result$row_keys, c("8507", "8532"))
  expect_identical(result$col_keys, c("8516", "8527"))
  expect_identical(rownames(result$counts), c("MALE", "FEMALE"))
  expect_identical(colnames(result$counts), c("Black or African American", "White"))
  expect_equal(unname(result$counts), matrix(c(20, 40, 60, NA), 2, 2))
  expect_true(result$suppressed)
  first <- list(stratified = TRUE, stratify_by = "gender_concept_id", strata_keys = "8532",
    strata = list(FEMALE = .profile_key_slice()))
  second <- list(stratified = TRUE, stratify_by = "gender_concept_id", strata_keys = "8532.0",
    strata = list(Female = .profile_key_slice(TRUE)))
  strata <- .pool_crosstab(list(a = first, b = second))$result
  expect_identical(strata$strata_keys, "8532")
  expect_identical(names(strata$strata), "FEMALE")
  expect_equal(strata$strata[[1]]$counts, result$counts)
})

test_that("value-count reader canonicalizes concept IDs in every public view", {
  raw <- list(a = data.frame(value = "8532", n = 20),
    b = data.frame(value = "8532.0", n = 30))
  conns <- list(a = 1L, b = 2L)
  testthat::local_mocked_bindings(.get_session = function(symbol) list(conns = conns, res_symbol = "omop"),
    .ds_safe_aggregate = function(conns, expr) raw, .package = "dsOMOPClient")
  result <- ds.omop.value.counts("person", "gender_concept_id", datasources = conns)
  expect_identical(result$per_site$b$value, "8532")
  expect_identical(result$pooled$value, "8532")
  expect_equal(result$pooled$n, 50)
})
