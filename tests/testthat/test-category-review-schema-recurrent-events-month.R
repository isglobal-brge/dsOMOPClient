test_that("R6 S2 / R7 D2 survival copies obey every patient component: recurrent_events month dates", {
  .schema_survival("recurrent_events", dates=list(omop_date_spec(precision="month")))
})
