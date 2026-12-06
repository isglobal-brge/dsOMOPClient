test_that("every closed catalogue item refuses before transport", {
  closed <- .omopClosedAnalyses()
  expect_gt(length(closed), 0L)
  for (id in names(closed)) {
    expect_error(ds.omop.analysis.run(id), "Closed:", info = id)
  }
  expect_invisible(.omopRefuseClosedAnalysis("achilles.1"))
  expect_invisible(.omopRefuseClosedAnalysis("future_item"))
  expect_error(ds.omop.achilles.heel(), "[Cc]losed|not available|refused")
  expect_error(ds.omop.ohdsi.results("cm_result"), "Closed:")
  expect_error(ds.omop.ohdsi.results("study_cm_result"), "Closed:")
})

test_that("typed summaries expose dsBase histogram defaults and fixed quantiles", {
  q <- omop_summary("quantiles", variable = "x")
  expect_identical(q$statistic, "quantiles")
  h <- omop_summary("numeric_histogram", variable = "x")
  expect_identical(h$method, "smallCellsRule")
  expect_equal(h$k, 3)
  expect_equal(h$noise, .25)
  expect_equal(h$bins, 10)
})
