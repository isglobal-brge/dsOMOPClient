# The remaining schema matrices are split by panel date, survival style,
# endpoint precision, and multi-component family. Every file runs by default.

test_that("R6 unprojected panels enumerate closed source analyses and generated measurements", {
  ctx <- .clf_setup(); .numeric_lexer()
  e <- omop_event("observation",c(45000120L,45000121L),name="e")
  output <- omop_output("panel",format="person_period",rows="p",columns=character(),
    options=list(sources=list(e),window=omop_window(0,20),bins=list(width=10),analyses=c("count","binary","mean"),
      source_analyses=list(e=c("binary","count")),outcomes=list(lab=e),exposures=list(active=omop_era(e,end="start",fallback="none")),
      carry_forward=list(e=list(lookback=30)),partition=list(age_bands=10,calendar="month")))
  recipe <- .schema_recipe(e,output)
  recipe$options$translate_concepts <- FALSE
  book <- .schema_books(recipe,ctx,"FullPanel")
  expect_true(all(c("period_start_days","period_end_days","days","age","age_band","calendar_month",
    "exposed_active","active_active","n_lab","e_45000120_binary","e_45000121_count","e_45000121_carry") %in% book[[1L]]$columns$name))
})

test_that("R6 panel public inventories handle closed exclusions and inactive analyses", {
  plan <- list(events=list(e=list(table="condition_occurrence",concept_set="codes")),
    concept_sets=list(codes=list(concepts=list(1L,2L,3L),exclude=list(concepts=list(2L)))))
  node <- list(options=list(sources=list(list(event="e")),analyses=list("count","binary","mean")))
  expect_identical(names(.codebookPanelColumns(plan,node)),c("period_start_days","period_end_days","days",
    "e_1_binary","e_1_count","e_3_binary","e_3_count"))
  node$options$analyses <- list("mean")
  expect_identical(names(.codebookPanelColumns(plan,node)),c("period_start_days","period_end_days","days"))
  node$options$sources <- list(list(interval="i")); node$options$analyses <- list("exposed_days","binary")
  expect_identical(names(.codebookPanelColumns(plan,node)),c("period_start_days","period_end_days","days","i_binary","i_exposed_days"))
})
