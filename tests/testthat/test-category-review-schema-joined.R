test_that("R6 joined dependents retain each component's final schema", {
  ctx <- .clf_setup(); .numeric_lexer()
  e <- omop_event("observation",45000120L,name="e")
  answer <- omop_category_reduce(omop_category_rows(e,"value_as_concept_id"),omop_reduce("mode"))
  panel <- omop_output("panel",format="person_period",rows="p",columns=c("yesno","e_binary"),
    options=list(sources=list(e),window=omop_window(0,20),bins=list(width=10),analyses=c("binary","count")),
    category_columns=list(yesno=omop_category_column("e_binary",category_spec=omop_category_spec(binary=omop_category_binary("factor")))))
  wide <- omop_output("wide",rows="p",columns="answer")
  joined <- omop_output("joined",format="joined",rows="p",grain="episode",columns=c("copy","e_binary"),
    options=list(from=list(list(output="panel"),list(output="wide")),cardinality="many_to_one"),
    category_columns=list(copy=omop_category_column("e_binary")))
  for(date in list(NULL,omop_date_spec(precision="month"))) for(mode in c("memory","staged"))
    .schema_books(.schema_recipe(e,list(panel,wide,joined),list(answer=answer),date),ctx,"JoinedPanel",mode)
})
