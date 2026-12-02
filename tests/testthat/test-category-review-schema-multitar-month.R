test_that("R6 multi-TAR dependents retain each component's final schema: month dates", {
  .schema_multitar(omop_date_spec(precision="month"))
})
