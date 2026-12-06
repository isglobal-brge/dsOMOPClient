test_that("incomplete centre tables never masquerade as an all-centre pool", {
  for (sites in list(c("A", "B"), c("A", "B", "C"))) {
    split <- matrix(c(10, 12), ncol = 1L, dimnames = list(c("a", "b"), sites[1L]))
    original <- list(output.list = list(TABLE_rvar.by.study_counts = split,
      TABLES.COMBINED_all.sources_counts = c(a = 10, b = 12),
      TABLES.COMBINED_all.sources_proportions = c(a = 10/22, b = 12/22)),
      validity.message = paste("Invalid table at", paste(sites[-1L], collapse = ", ")),
      chisq.tests = list(p.value = 0.1))
    out <- .conceptTableCentreGate(original)
    expect_identical(out$output.list$TABLE_rvar.by.study_counts, split)
    expect_false(any(grepl("COMBINED", names(out$output.list), fixed = TRUE)))
    expect_null(out$chisq.tests)
    class(out) <- c("dsomop_table", "list")
    expect_error(as.table(out), "Combined result unavailable")
    nested <- original; nested$output.list <- list(output.list = original$output.list)
    expect_false(any(grepl("COMBINED", names(.conceptTableCentreGate(nested)$output.list$output.list), fixed = TRUE)))
    original$validity.message <- "Data in all studies were valid"
    expect_identical(.conceptTableCentreGate(original), original)
  }
})
