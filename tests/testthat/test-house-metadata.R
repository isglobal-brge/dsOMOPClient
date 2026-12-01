test_that("prospective reference text and date columns have typed semantics", {
  event <- omop_event("observation", 1L, name = "event")
  recipe <- omop_recipe(events = list(event),
    variables = list(day = omop_date("2020-01-01")),
    outputs = list(omop_output("wide", format = "wide"),
      omop_output("sparse", format = "sparse", columns = character(),
        options = list(sources = list(event), analyses = "count"))))
  books <- recipe_codebook(recipe)
  for (book in books) {
    columns <- book$columns
    expect_false(any(columns$r_type %in% c("Date", "character") &
                       columns$semantic_type == "numeric"))
    expect_true(all(columns$semantic_type[columns$r_type == "Date"] == "date"))
    expect_true(all(columns$unit[columns$r_type == "Date"] == "not_applicable"))
  }
  reference <- books[["sparse/covariateRef"]]$columns
  expect_true(all(reference$semantic_type[reference$r_type == "character"] == "character"))
})
