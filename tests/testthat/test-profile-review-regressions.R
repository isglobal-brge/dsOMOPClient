test_that("F1 signed zero pools with concept zero", {
  expect_identical(.conceptIdKey(c(-0, 0)), c("0", "0"))
  zeros <- c("-0", "-0.0", "-00.", "-0e9999", "+00.000e-9999", "0")
  expect_identical(.conceptIdKey(zeros), rep("0", length(zeros)))
  a <- data.frame(value = "-0.0", n = 20)
  b <- data.frame(value = "0", n = 30)
  out <- .pool_result(list(a = a, b = b), "value_counts",
                       options = list(concept_values = TRUE))$result
  expect_identical(out$value, "0")
  expect_equal(out$n, 50)
})

test_that("F2 duplicate canonical keys never silently select one released count", {
  a <- data.frame(value = c("8516", "8527"), n = c(335, 100), n_persons = c(335, NA))
  b <- data.frame(value = c("8516", "08516", "8527"), n = c(300, 35, 40),
                  n_persons = c(300, 35, 40))
  for (policy in c("strict", "pooled_only_ok")) {
    out <- .pool_result(list(plain = a, mixed = b), "value_counts", policy,
                         options = list(concept_values = TRUE))
    expect_false("8516" %in% out$result$value)
    expect_equal(out$result$n, 140)
    expect_true(is.na(out$result$n_persons))
    expect_true(any(grepl("duplicat", out$warnings, ignore.case = TRUE)))
    all_dup <- .pool_result(list(plain = a[1, ], mixed = b[1:2, ]), "value_counts", policy,
                             options = list(concept_values = TRUE))
    expect_true(is.null(all_dup$result) || nrow(all_dup$result) == 0L)
    # Prevalence and categorical drilldown use this same helper with ID keys.
    names(a)[1] <- names(b)[1] <- "concept_id"
    direct <- .pool_top_k(list(plain = a, mixed = b), "n", 10, policy)
    expect_identical(direct$result$concept_id, "8527")
    expect_true(any(grepl("duplicat", direct$warnings, ignore.case = TRUE)))
    names(a)[1] <- names(b)[1] <- "value"
  }
})

test_that("F2 value-count readers retain raw labels from older servers", {
  raw <- list(mixed = data.frame(value = c("8516", "08516"), n = c(300, 35),
                                 concept_name = "Black"))
  conns <- list(mixed = 1L)
  testthat::local_mocked_bindings(
    .get_session = function(symbol) list(conns = conns, res_symbol = "omop"),
    .ds_safe_aggregate = function(conns, expr) raw, .package = "dsOMOPClient")
  out <- ds.omop.value.counts("person", "race_concept_id", datasources = conns)
  expect_identical(out$per_site$mixed$value, c("8516", "8516"))
  expect_identical(out$per_site$mixed$concept_name, c("Black [8516]", "Black [08516]"))
  expect_true(is.null(out$pooled) || nrow(out$pooled) == 0L)
})

.review_key_slice <- function(n) list(
  row_col = "gender_concept_id", col_col = "ethnicity_concept_id", count_mode = "persons",
  row_keys = c("8507", "8532"), col_keys = c("38003563", "38003564"),
  row_levels = c("MALE", "FEMALE"), col_levels = c("A", "B"),
  counts = matrix(n, 2, 2, dimnames = list(c("MALE", "FEMALE"), c("A", "B"))))

test_that("F2 duplicate stratum keys cannot select a different site's first slice", {
  a <- list(stratified = TRUE, stratify_by = "race_concept_id",
    strata_keys = c("8516", "8527"),
    strata = list(Black = .review_key_slice(20), White = .review_key_slice(30)))
  b <- list(stratified = TRUE, stratify_by = "race_concept_id",
    strata_keys = c("08516", "8516", "8527"),
    strata = setNames(list(.review_key_slice(10), .review_key_slice(75), .review_key_slice(40)),
                       c("Black [08516]", "Black [8516]", "White")))
  for (policy in c("strict", "pooled_only_ok")) {
    out <- .pool_result(list(plain = a, mixed = b), "crosstab", policy)
    expect_false("8516" %in% out$result$strata_keys)
    expect_true(all(out$result$strata$White$counts == 70))
    others <- out$result$strata[setdiff(names(out$result$strata), "White")]
    expect_true(all(vapply(others, function(s) is.null(s) || all(is.na(s$counts)), logical(1))))
    expect_true(any(grepl("duplicat", out$warnings, ignore.case = TRUE)))
  }
  # Existing refusal of ambiguous cross-tab axes must remain in force.
  b_axis <- .review_key_slice(10)
  b_axis$row_keys <- c("08516", "8516")
  refused <- .pool_crosstab_slice(list(a = .review_key_slice(20), b = b_axis))
  expect_null(refused$result)
  expect_match(refused$warnings, "duplicated")
})
