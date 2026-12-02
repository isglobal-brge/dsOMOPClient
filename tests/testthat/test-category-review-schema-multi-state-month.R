test_that("R6 S2 / R7 D2 survival copies obey every patient component: multi_state month dates", {
  .schema_survival("multi_state", dates=list(omop_date_spec(precision="month")))
})
