# WS-8 (review, test quality): v1-selected recipes send exactly the plan the
# tagged dsOMOPClient 2.10.2 compiler produced (fixtures/v1-plans-2.10.2.json,
# generated from tag 2.10.2, client commit 7eb2f6c), and every entry point --
# library -- sends that full selected payload.

.payload_fixtures <- function() {
  jsonlite::fromJSON(testthat::test_path("fixtures", "v1-plans-2.10.2.json"),
                     simplifyVector = FALSE)
}
.fixture_recipe <- function(f) eval(parse(text = f$recipe), asNamespace("dsOMOPClient"))

test_that("v1-selected recipes encode exactly as the tagged 2.10.2 compiler", {
  fx <- .payload_fixtures()
  expect_length(fx, 16L)
  for (f in fx) {
    plan <- dsOMOPClient:::.recipe_plan_auto(.fixture_recipe(f))
    expect_s3_class(plan, "omop_plan")
    expect_identical(dsOMOPClient:::.ds_encode(plan), f$payload, info = f$name)
  }
})


test_that("validate, preview and explain preserve every tagged representative payload", {
  state <- .legacy_federation(old = "old", new = "new")
  sent <- list()
  destinations <- list()
  testthat::local_mocked_bindings(
    .ds_safe_aggregate = function(conns, expr, ...) {
      sent[[length(sent) + 1L]] <<- expr
      destinations[[length(destinations) + 1L]] <<- names(conns)
      stats::setNames(rep(list(list()), length(conns)), names(conns))
    }, .package = "dsOMOPClient")
  for (f in .payload_fixtures()) {
    sent <- destinations <- list()
    r <- .fixture_recipe(f)
    recipe_validate(r)
    recipe_preview(r)
    ex <- recipe_explain(r, detail = "summary", conns = list(old = "old", new = "new"))
    methods <- vapply(sent, function(e) as.character(e[[1L]]), "")
    expect_identical(methods, c("omopPlanPreviewDS", "omopPlanPreviewDS", "omopPlanExplainDS"), info = f$name)
    for (e in sent) expect_identical(e[[3L]], f$payload, info = f$name)
    expect_identical(destinations, list(c("old", "new"), c("old", "new"), "new"), info = f$name)
    expect_identical(dsOMOPClient:::.ds_encode(ex$payload), f$payload, info = f$name)
    expect_null(ex$plan)
    expect_null(ex$digest)
    expect_match(paste(ex$text, collapse = "\n"), "Server explain is unavailable on old")
    # Since 2.10.6 no legacy call runs: every site must reconcile concept factors.
    expect_match(paste(ex$text, collapse = "\n"),
      "Execution on these servers would be refused: Concept factors require server support for output.concept_labels on: old",
      fixed = TRUE)
  }
})
