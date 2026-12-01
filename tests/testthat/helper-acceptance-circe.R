# The old recipe-12 reference applies First after observation eligibility.
# Circe applies PrimaryCriteriaLimit before observation and has two later,
# independent limits. Keep the frozen fixture unchanged and spell out this
# one reviewed semantic correction, rather than accepting an arbitrary digest.
.circe_staged_reference <- function(plan) {
  expect_identical(plan$populations$t2dm_first$index$select, "first_eligible")
  expect_equal(plan$populations$t2dm_first$where,
    list(observed = list(before = 365, after = 0)))
  plan$events$type_2_diabetes_dx$circe <- list(first = FALSE)
  plan$populations$t2dm_first$index$select <- "all"
  plan$populations$t2dm_first$index$circe <- list(
    primary_limit = "first", qualified_limit = "first", expression_limit = "first",
    prior_days = 365L, post_days = 0L, end_field = "observation_end",
    end_offset = 0L, censors = list(), collapse_pad = 0L)
  plan$populations$t2dm_first$where <- NULL
  plan
}

