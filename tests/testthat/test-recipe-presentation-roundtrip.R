test_that("public recipe interchange and R code retain concept presentation maps", {
  variables <- list(
    native = omop_variable("category", event = omop_event("observation", 1),
      reducer = omop_reduce("last_value", value = "value_as_concept_id"),
      labels = c("2" = "Merged", "3" = "Merged"), column_names = c(category = "education")),
    legacy = omop_variable("category", table = "observation", column = "value_as_concept_id", format = "last_value",
      labels = c("2" = "Category"), column_names = c(category = "education")))
  for (variable in variables) {
    recipe <- omop_recipe(variables = variable,
      outputs = omop_output("baseline", format = "wide"),
      labels = c("1" = "Recipe label"), column_names = c(category = "renamed"))
    expected <- recipe_to_plan(recipe)
    for (rebuilt in list(recipe_import_json(recipe_export_json(recipe)),
                         recipe_import_yaml(recipe_export_yaml(recipe)))) {
      expect_identical(rebuilt$options$labels, recipe$options$labels)
      expect_identical(rebuilt$options$column_names, recipe$options$column_names)
      expect_identical(rebuilt$variables$category$labels, variable$labels)
      expect_identical(rebuilt$variables$category$column_names, variable$column_names)
      expect_identical(recipe_to_plan(rebuilt), expected)
    }
    env <- new.env(parent = asNamespace("dsOMOPClient"))
    eval(parse(text = recipe_to_code(recipe)), env)
    expect_identical(recipe_to_plan(env$recipe), expected)
  }
})

test_that("imported presentation maps retain constructor validation", {
  r <- omop_recipe(variables = list(sex = omop_sex()),
    outputs = omop_output("baseline", format = "wide"), labels = c("1" = "Label"))
  text <- recipe_export_json(r)
  malformed <- sub('"1": "Label"', '"1": 100', text, fixed = TRUE)
  expect_error(recipe_import_json(malformed), "object of strings")
  malformed <- sub('"1": "Label"', '"invalid": "Label"', text, fixed = TRUE)
  expect_error(recipe_import_json(malformed), "canonical concept IDs")
})
