# Disclosure regressions for dsOMOPClient 2.11.3: Achilles readers request one
# analysis per call (dsOMOP 2.11.3 refuses nested analyses in one result).

test_that("disclosure regression W1: Achilles readers send one analysis per request", {
  for (method in c("omopAchillesResultsDS", "omopAchillesDistributionDS")) {
    sent <- list()
    local_mocked_bindings(.ds_safe_aggregate = function(conns, expr) {
      ids <- expr[[3L]]
      sent[[length(sent) + 1L]] <<- list(method = as.character(expr[[1L]]), ids = ids)
      if (length(ids) != 1L) stop("server refuses several analyses")
      stats::setNames(lapply(names(conns), function(server) data.frame(analysis_id = ids,
        stratum_1 = if (ids == 113L) c("1", "2") else NA_character_,
        count_value = if (ids == 113L) c(30, 10) else 40)), names(conns))
    })
    conns <- list(a = NULL, b = NULL)
    out <- .achilles_read_each(conns, method, "res", c(1L, 113L, 1L))
    expect_identical(vapply(sent, `[[`, "", "method"), rep(method, 2L))
    expect_identical(lapply(sent, `[[`, "ids"), list(1L, 113L))
    expect_identical(names(out), c("a", "b"))
    for (server in names(out)) {
      expect_identical(out[[server]]$analysis_id, c(1L, 113L, 113L))
      expect_identical(out[[server]]$count_value, c(40, 30, 10))
    }
    expect_null(attr(out, "ds_errors"))
    expect_error(.achilles_read_each(conns, method, "res", integer()), "At least one")
  }
})

test_that("disclosure regression W1: a failed analysis request reports its server, never a partial frame", {
  local_mocked_bindings(.ds_safe_aggregate = function(conns, expr) {
    id <- expr[[3L]]
    out <- stats::setNames(lapply(names(conns), function(server)
      data.frame(analysis_id = id, count_value = 40)), names(conns))
    if (id == 2002L) {
      out$b <- NULL
      attr(out, "ds_errors") <- list(b = "Disclosive: withheld")
    }
    out
  })
  out <- .achilles_read_each(list(a = NULL, b = NULL), "omopAchillesResultsDS", "res", c(2000L, 2002L))
  expect_identical(names(out), "a")
  expect_identical(out$a$analysis_id, c(2000L, 2002L))
  expect_identical(attr(out, "ds_errors"), list(b = "Disclosive: withheld"))
})
