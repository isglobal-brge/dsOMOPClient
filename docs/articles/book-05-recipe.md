<div id="main" class="col-md-9" role="main">

# 5. A first recipe

<div class="learn-box">

**What you will learn**

Build education and cause-of-death columns, predict their output, and
request category counts.

</div>

**You need:** the client packages and the Opal login from [Getting
started](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.md).
This chapter uses `omop.questionnaire`, the synthetic questionnaire
study described there.

<div class="section level2">

## Start this chapter

Log in first:

<div id="cb1" class="sourceCode">

``` r
library(dsOMOPClient)
conns <- ds.omop.login("https://localhost:8443", user = "administrator",
  password = "password", resource = "omop.questionnaire", server = "site")$conns
```

</div>

The connection is ready; `conns` identifies the server used by the
analysis calls.

The questionnaire has 48 people. Of these, 24 answered the education
question (twice each), 36 have a recorded death, and 12 have neither
education nor death. These are the teaching data described in [Getting
started](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.md).

</div>

<div class="section level2">

## Select the education question

An *event* describes records of interest. It is a definition on your
computer, not a downloaded table. We have switched from chapter 4’s
GiBleed asthma search to the questionnaire dataset. First look up its
education question by concept:

<div id="cb2" class="sourceCode">

``` r
question <- ds.omop.concept.lookup(900001L, datasources = conns)
question$pooled[c("concept_id", "concept_name")]
```

</div>

Education question is concept **900001**, found in [chapter
4](https://isglobal-brge.github.io/dsOMOPClient/articles/book-04-vocabulary.md).
Use that ID to select observations:

<div id="cb3" class="sourceCode">

``` r
education_event <- omop_event("observation", concepts = 900001L)
```

</div>

The server will select observations whose question is Education
question.

</div>

<div class="section level2">

## Choose one answer per person

A *reducer* turns possibly many records into one value. Use the latest
nonmissing coded answer, ordered by the observation date:

<div id="cb4" class="sourceCode">

``` r
education <- omop_variable(
  event = education_event,
  reducer = omop_reduce("last_value", value = "value_as_concept_id"))
education
```

</div>

This makes one categorical column. It does not create a separate binary
column for every education level. A same-date tie uses the documented
deterministic record ordering; it does not mean “largest answer ID”.

</div>

<div class="section level2">

## Add cause of death

<div id="cb5" class="sourceCode">

``` r
cause <- omop_variable(
  event = omop_event("death"),
  reducer = omop_reduce("first_value", value = "cause_concept_id"))
```

</div>

Here the value comes from `cause_concept_id`. Do not substitute
`cause_source_value`: that is the verbatim source code, such as an
ICD-10 code, rather than the standard concept used for translated
categories. Source-value fields are blocked on this route.

</div>

<div class="section level2">

## Describe a wide table

*Wide* means one column per variable. *Person grain* means one row per
person. The native all-person population retains people who have neither
answer nor death.

<div id="cb6" class="sourceCode">

``` r
people <- omop_recipe(
  variables = list(education = education, cause_of_death = cause),
  outputs = omop_output("people", format = "wide", grain = "person"))
```

</div>

`person_id` is included automatically as a pseudonym. Missing records
produce missing values. The roster does not require an extra identifier
variable.

</div>

<div class="section level2">

## Predict: read the recipe explanation

Before running, predict **48 rows and three columns**: the automatic
person key, education and cause of death. Education should have **24
missing values**. Both variables read all recorded history because no
time window restricts them.

<div id="cb7" class="sourceCode">

``` r
recipe_explain(people, datasources = conns)
```

</div>

The default overview names the output, source tables, population and
final minimum-person rule. It describes the definition; it does not
estimate patient counts. For the selected values, windows and
missing-value rules, ask for the complete explanation:

<div id="cb8" class="sourceCode">

``` r
recipe_explain(people, detail = "semantics", offline = TRUE)
```

</div>

`offline = TRUE` reads the recipe without contacting a server. It cannot
confirm that the connected resource supports the recipe.

</div>

<div class="section level2">

## Run: assign the result

<div id="cb9" class="sourceCode">

``` r
recipe_execute(people, out = c(people = "D_people"), datasources = conns)
```

</div>

Nothing comes back to you: the output named `people` is now `D_people`,
a table kept on the server. Concept-valued columns are labelled factors
because of their declared type. The names `education` and
`cause_of_death` need no `_concept_id` suffix.

</div>

<div class="section level2">

## Verify: check what you got

Use `DSI::datashield.symbols()` to list assigned server objects. Then
check the size, column names, type and missingness. These calls return
metadata or checked aggregates; they never retrieve patient rows.

<div id="cb10" class="sourceCode">

``` r
DSI::datashield.symbols(conns)
```

</div>

`D_people` is present alongside the `omop` resource handle: the
extraction has created a private analysis table.

<div id="cb11" class="sourceCode">

``` r
dsBaseClient::ds.dim("D_people", datasources = conns)
```

</div>

The 48 rows correspond to all 48 people, including people with missing
answers. The three columns match the prediction.

<div id="cb12" class="sourceCode">

``` r
dsBaseClient::ds.colnames("D_people", datasources = conns)
```

</div>

`person_id` is the automatic protected key; the other two columns are
the variables we requested.

<div id="cb13" class="sourceCode">

``` r
dsBaseClient::ds.class("D_people$education", datasources = conns)
```

</div>

Education is a factor, which stores categories. `dsomop_concept_factor`
records that these categories come from OMOP concepts.

<div id="cb14" class="sourceCode">

``` r
dsBaseClient::ds.numNA("D_people$education", datasources = conns)
```

</div>

The 24 missing values are people with no education answer. The next
category table completes the **predict, run, verify** loop. In later
lessons, choose the one check that helps answer the current question.

</div>

<div class="section level2">

## Count the education categories

<div id="cb15" class="sourceCode">

``` r
education_table_result <- dsBaseClient::ds.table("D_people$education", useNA = "no", datasources = conns)
education_table_result$output.list$TABLES.COMBINED_all.sources_counts
```

</div>

There are 12 people whose **latest** answer is Secondary education and
12 whose latest answer is University education. Every respondent gave
both answers at different times; these are counts of the selected latest
answer, not everyone who ever gave each answer. `useNA = "no"` leaves
out the 24 missing values.

</div>

<div class="section level2">

## Count causes

<div id="cb16" class="sourceCode">

``` r
ds.omop.table("D_people", "cause_of_death", datasources = conns)
```

</div>

The table shows 24 myocardial infarctions and 12 pneumonias.
`ds.omop.table()` returns the same object as dsBase’s `ds.table()`
(counts and proportions for each site and combined), with the exact
published labels and the categories that nobody has; printing shows the
combined table and each site’s. Missing causes are excluded here; the
exercise below will include them. Absence of a death record is not proof
of survival.

</div>

<div class="section level2">

## Give a question your own yes/no labels

[Chapter
4](https://isglobal-brge.github.io/dsOMOPClient/articles/book-04-vocabulary.md)
identifies Fever question as **900002**, Yes as **900301**, and No as
**900302**. Here is a label map keyed by those answer IDs:

<div id="cb17" class="sourceCode">

``` r
fever <- omop_variable(
  event = omop_event("observation", concepts = 900002L),
  reducer = omop_reduce("last_value", value = "value_as_concept_id"),
  labels = c("900301" = "yes", "900302" = "no"))
```

</div>

The map is keyed by answer concepts. It changes presentation, not which
question is selected. Missing fever answers remain missing; they do not
become “no”.

<div id="cb18" class="sourceCode">

``` r
answers <- omop_recipe(
  variables = list(education = education, fever = fever, cause_of_death = cause),
  outputs = omop_output("people", format = "wide", grain = "person"))
recipe_execute(answers, out = c(people = "D_answers"), datasources = conns)
```

</div>

<div id="cb19" class="sourceCode">

``` r
yes_no_result <- dsBaseClient::ds.table("D_answers$fever", useNA = "no", datasources = conns)
yes_no_result$output.list$TABLES.COMBINED_all.sources_counts
```

</div>

The table contains 12 “yes” and 12 “no” answers, using your lower-case
labels. The other 24 people did not answer; they are excluded by
`useNA = "no"`. See [chapter
10](https://isglobal-brge.github.io/dsOMOPClient/articles/book-10-harmonise.md)
for the same operation across two different vocabularies.

</div>

<div class="section level2">

## Exercise 1: first answer instead of last

Take each person’s first education answer. Do the totals for each
category reveal that people changed answers?

Solution

<div id="cb20" class="sourceCode">

``` r
first_education <- omop_variable(event = education_event,
  reducer = omop_reduce("first_value", value = "value_as_concept_id"))
comparison <- omop_recipe(variables = list(first = first_education, last = education),
  outputs = omop_output("people", format = "wide", grain = "person"))
recipe_execute(comparison, out = c(people = "D_education_change"), datasources = conns)
dsBaseClient::ds.table(
  "D_education_change$first", "D_education_change$last", useNA = "no",
  datasources = conns)$output.list$TABLES.COMBINED_all.sources_counts
```

</div>

Rows show first answers and columns show last answers. The off-diagonal
cells show 12 people changing from Secondary to University and 12
changing in the opposite direction. The first and last category totals
are both 12/12, so those totals alone hide every respondent’s change.

</div>

<div class="section level2">

## Exercise 2: include missing causes

Count causes with dsBase and include people without a coded cause.

Solution

<div id="cb21" class="sourceCode">

``` r
dsBaseClient::ds.table("D_people$cause_of_death",
  useNA = "always", datasources = conns)$output.list$TABLES.COMBINED_all.sources_counts
```

</div>

The 24 myocardial infarctions, 12 pneumonias and 12 missing causes
account for all 48 people. Missing is not another coded cause and does
not establish survival.

</div>

<div class="section level2">

## Exercise 3: why not use the source code?

Try compiling a cause variable based on `cause_source_value`. Does
renaming it make that source field available?

Solution

<div id="cb22" class="sourceCode">

``` r
source_cause <- omop_recipe(variables = list(cause = omop_variable(
  event = omop_event("death"),
  reducer = omop_reduce("first_value", value = "cause_source_value"))))
recipe_to_plan(source_cause)
```

</div>

The source-value field is blocked before execution. A new variable name
does not change its protection; use `cause_concept_id` for the coded
cause.

</div>

<div class="section level2">

## Recap

An event selects records, a reducer selects a value, and a wide output
arranges private rows. Only the aggregate returns to you.

**Next:** [6. Events, windows and
reducers](https://isglobal-brge.github.io/dsOMOPClient/articles/book-06-events.md).

</div>

</div>
