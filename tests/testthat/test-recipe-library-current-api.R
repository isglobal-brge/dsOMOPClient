.library_death_recipe <- function(translate = TRUE) {
  r <- recipe_library_instantiate("demographics.death_cause",
    index = omop_event("death"), horizon = 0L)
  r$options$translate_concepts <- translate
  r
}

test_that("library concept factors use automatic lists with either label style and transport", {
  ctx <- .cvl_setup()
  withr::local_options(list(dsomop.safe_labels = TRUE))
  for (translate in c(TRUE, FALSE)) for (mode in c("memory", "staged")) {
    symbol <- paste0("D_library_", translate, "_", mode)
    result <- recipe_execute(.library_death_recipe(translate),
      out = c(death_cause = symbol), symbol = "cvl", datasources = ctx$conns,
      output_mode = mode)
    levels <- .cvl_shared(ctx, symbol, "cause_concept_id")
    expect_length(levels, 69L)
    if (translate) expect_true(all(grepl("^[A-Za-z0-9._+-]+$", levels)))
    else expect_setequal(levels, as.character(c(.cvl_root, .cvl_causes)))
    expect_true(all(vapply(.cvl_frames(ctx, symbol), function(f)
      all(f$death_recorded == 1L & f$death_days == 0L), logical(1))))
    expect_true(length(recipe_codebook(result)) > 0L)
  }
})

test_that("library concepts use adaptive public containers without changing values", {
  leaves <- 992001000L + 0:299
  ctx <- .cvl_setup(levels_max = "10", deaths = list(
    rep(leaves[1:12], each = 4L), rep(leaves[1:8], each = 5L),
    rep(leaves[201:212], each = 4L)))
  withr::local_options(list(dsomop.safe_labels = TRUE))
  root <- 992000000L; groups <- 992000001:992000003
  ids <- c(root, groups, leaves)
  parents <- rep(groups, each = 100L)
  hierarchy <- rbind(data.frame(a = ids, d = ids, depth = 0L),
    data.frame(a = root, d = c(groups, leaves), depth = c(rep(1L, 3L), rep(2L, 300L))),
    data.frame(a = parents, d = leaves, depth = 1L))
  names(hierarchy) <- c("ancestor_concept_id", "descendant_concept_id", "min_levels_of_separation")
  hierarchy$max_levels_of_separation <- hierarchy$min_levels_of_separation
  for (path in ctx$paths) {
    db <- DBI::dbConnect(RSQLite::SQLite(), path)
    DBI::dbWriteTable(db, "concept", data.frame(concept_id = ids,
      concept_name = paste("Finding", ids), domain_id = "Condition",
      vocabulary_id = "LibraryHierarchy", concept_class_id = "Finding", standard_concept = "S",
      concept_code = as.character(ids), valid_start_date = "2000-01-01",
      valid_end_date = "2099-12-31", invalid_reason = NA_character_), append = TRUE)
    DBI::dbWriteTable(db, "concept_ancestor", hierarchy, append = TRUE)
    DBI::dbDisconnect(db)
  }
  recipe_execute(.library_death_recipe(FALSE), out = c(death_cause = "D_adaptive_library"),
    symbol = "cvl", datasources = ctx$conns)
  levels <- .cvl_shared(ctx, "D_adaptive_library", "cause_concept_id")
  expect_setequal(levels, as.character(c(groups[c(1, 3)], leaves[c(1:100, 201:300)])))
  frames <- .cvl_frames(ctx, "D_adaptive_library")
  expect_identical(as.character(frames$site1$cause_concept_id), as.character(rep(leaves[1:12], each = 4L)))
})

test_that("duplicating a published library value cannot loosen density or support", {
  ctx <- .cvl_setup(deaths = list(910101:910130, rep(910001:910008, each = 5L),
    rep(910001:910008, each = 5L)))
  withr::local_options(list(dsomop.safe_labels = TRUE))
  recipe_execute(.library_death_recipe(FALSE), out = c(death_cause = "D_density_library"),
    symbol = "cvl", datasources = ctx$conns)
  ds.omop.bind_rows("D_density_library", "D_density_library", newobj = "D_density_twice",
    symbol = "cvl", datasources = ctx$conns)
  ds.omop.select("D_density_twice", cols = "cause_concept_id", newobj = "D_density_selected",
    symbol = "cvl", datasources = ctx$conns)
  for (symbol in c("D_density_library", "D_density_twice", "D_density_selected")) {
    # Projection uses ordinary discovery, retaining the person key for density.
    # Reconciled inputs also offer the separate levels-in-use report.
    call <- if (symbol == "D_density_selected") call("omopFactorLevelsDS", as.symbol(symbol)) else
      call("omopFactorLevelsDS", as.symbol(symbol),
        dsOMOPClient:::.ds_encode(list(columns = list("*"))))
    report <- DSI::datashield.aggregate(ctx$conns["site1"], call)[[1L]]
    expect_true("cause_concept_id" %in% report$unsafe)
    expect_null(report$occurring$cause_concept_id)
    expect_null(report$levels$cause_concept_id)
  }
  before <- DSI::datashield.symbols(ctx$conns)
  suppressWarnings(expect_error(ds.omop.filter("D_density_selected", var = "cause_concept_id",
    op = "==", value = "910101", newobj = "D_tiny_library", symbol = "cvl",
    datasources = ctx$conns), "rolled back.*insufficient individuals"))
  expect_identical(DSI::datashield.symbols(ctx$conns), before)
})

test_that("library small-category publication retains secondary suppression", {
  skip_if_not_installed("dsBase")
  skip_if_not_installed("dsBaseClient")
  ctx <- .cvl_setup(deaths = list(c(rep(910101L, 10L), 910102L, 910103L,
    rep(910104L, 4L), rep(910105L, 12L)), rep(910001:910004, each = 5L),
    rep(910001:910004, each = 5L)))
  withr::local_options(list(dsomop.safe_labels = TRUE))
  r <- .library_death_recipe(FALSE)
  before <- DSI::datashield.symbols(ctx$conns)
  expect_error(recipe_execute(r, out = c(death_cause = "D_small_library"), symbol = "cvl",
    datasources = ctx$conns, output_mode = "staged", small_categories = "missing"), "in-memory")
  expect_identical(DSI::datashield.symbols(ctx$conns), before)
  recipe_execute(r, out = c(death_cause = "D_small_library"), symbol = "cvl",
    datasources = ctx$conns, small_categories = "missing")
  frame <- .cvl_frames(ctx, "D_small_library")$site1
  expect_true(is.factor(frame$cause_concept_id))
  expect_equal(sum(is.na(frame$cause_concept_id)), 6L)
  expect_setequal(stats::na.omit(as.character(frame$cause_concept_id)), c("910101", "910105"))
  result <- ds.omop.table("D_small_library", "cause_concept_id", datasources = ctx$conns)
  expect_identical(result$validity.message, "Data in all studies were valid")
  counts <- result$output.list$TABLE_rvar.by.study_counts
  expect_equal(unname(counts[c("910101", "910105"), "site1"]), c(10, 12))
})
