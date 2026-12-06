<div id="main" class="col-md-9" role="main">

# 11. Reusable studies and standalone verbs

<div class="learn-box">

**What you will learn**

Bind typed parameters, use omop_study and shortcuts, then derive and
filter columns without bringing rows to your computer.

</div>

**You need:** the client packages and the Opal login from [Getting
started](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.md).
This chapter uses `omop.synthea`, the public synthetic Synthea27Nj data.

<div class="section level2">

## Start this chapter

Log in first:

<div id="cb1" class="sourceCode">

``` r
library(dsOMOPClient)
conns <- ds.omop.login("https://localhost:8443", user = "administrator",
  password = "password", resource = "omop.synthea", server = "site")$conns
```

</div>

The connection is ready; `conns` identifies the server used by the
analysis calls.

</div>

<div class="section level2">

## Describe the setting as a parameter

A *parameter* is a named, typed placeholder in a study definition. It
lets you reuse a recipe without editing its logic. It is not R code or
SQL text.

<div id="cb2" class="sourceCode">

``` r
setting <- omop_param("setting", type = "concept_set")
setting
```

</div>

This parameter accepts concept sets. A separate date parameter would
declare a date type; give each changing input its own appropriate type.

</div>

<div class="section level2">

## Build a template

<div id="cb3" class="sourceCode">

``` r
template <- omop_study(omop_event("visit_occurrence", concepts = setting),
  outputs = "baseline", baseline = list(
    prior_visits = omop_count("visit_occurrence", window = omop_window(-365, -1)),
    age = omop_age_at("index")))
recipe_params(template)
```

</div>

`omop_study()` returns an ordinary recipe. It creates an indexed
population and baseline output. We explicitly exclude day zero from the
prior-visit count. The parameter list shows that `setting` still needs a
concept set. Compilation refuses an unbound template:

<div id="cb4" class="sourceCode">

``` r
recipe_to_plan(template)
```

</div>

The error names `setting` and asks you to bind it. The template defines
how to select people, but has not yet chosen which visit setting starts
the study.

</div>

<div class="section level2">

## Bind and inspect

<div id="cb5" class="sourceCode">

``` r
outpatient <- recipe_bind(template, setting = 9202L)
recipe_params(outpatient)
```

</div>

The empty parameter list means the bound copy has no remaining
placeholders. Binding preserves the original template. Concept 9202 is
the Outpatient Visit setting, found in [chapter
4](https://isglobal-brge.github.io/dsOMOPClient/articles/book-04-vocabulary.md).
Inpatient Visit is **9201**. These select setting, not the record’s
provenance type.

<div id="cb6" class="sourceCode">

``` r
recipe_execute(outpatient, out = c(baseline = "D_param_outpatient"), datasources = conns)
dsBaseClient::ds.summary("D_param_outpatient$age", datasources = conns)
dsBaseClient::ds.numNA("D_param_outpatient$age", datasources = conns)
```

</div>

The server computes completed age at the first outpatient visit. The
median is 2.5 years, reflecting that many first visits in this synthetic
life history occur in childhood. `ds.numNA()` reports no missing age:
all 28 people contribute.

</div>

<div class="section level2">

## Read the simple-layer defaults

<div id="cb7" class="sourceCode">

``` r
recipe_explain(outpatient, detail = "summary", offline = TRUE)
```

</div>

The detailed overview identifies the population, prior-visit count,
completed age and baseline output. The study’s default index selection
is `first`. The population uses the default coverage policy; all
requirements are combined with AND. Baseline has episode rows. For
survival, supply outcomes and an explicit follow-up definition. For
example,
`follow_up = list(start = 1, end = 365, censor = c("observation_end", "death"))`
describes a year after entry, ending sooner at a listed censor. The
[output
chapter](https://isglobal-brge.github.io/dsOMOPClient/articles/book-08-outputs.md)
executes the corresponding native survival format.

</div>

<div class="section level2">

## Shortcuts expand into ordinary variables

Use a shortcut when its defaults match your question; use an explicit
reducer when you need more control. `before = 365` includes day zero,
while `after = 365` starts at day one. Without either, most shortcuts
use all history through entry.

[Chapter
4](https://isglobal-brge.github.io/dsOMOPClient/articles/book-04-vocabulary.md)
identifies blood hemoglobin as **3000963** and gram per deciliter as
**8713**.

<div id="cb8" class="sourceCode">

``` r
shortcuts <- omop_study(omop_event("measurement", 3000963L), outputs = "baseline",
  baseline = list(ever = omop_ever("measurement", 3000963L, before = 365),
    count = omop_count("measurement", 3000963L, before = 365),
    value = omop_value_at_index("measurement", 3000963L,
      tolerance = c(-30, 0), unit = 8713L)))
recipe_execute(shortcuts, out = c(baseline = "D_shortcuts"), datasources = conns)
```

</div>

<div id="cb9" class="sourceCode">

``` r
dsBaseClient::ds.table("D_shortcuts$ever",
  useNA = "no", datasources = conns)$output.list$TABLES.COMBINED_all.sources_counts
```

</div>

All 28 people have ever = 1 because the index hemoglobin measurement
itself is included. To ask about measurements strictly before entry use
`window = omop_window(-365, -1)` instead. First/last/mean/min/max-value
shortcuts use the same event and window model. `omop_history()` bundles
named ever variables; it does not define a new language.

</div>

<div class="section level2">

## Create columns on an assigned table

`ds.omop.mutate()` creates or replaces columns on a private
`omop.table`. Although its notation looks like R, the client sends a
**mutate** data request: the server validates a closed grammar and
column types. It never runs arbitrary R code. Bare names refer to
columns, including earlier assignments in the same call; literal
numbers, strings, booleans and missing values are allowed.

The grammar supports `+`, `-`, `*`, `/`, comparisons of a column with a
literal, `ifelse`, `case_when`, `coalesce`, and `cut` with public
breaks. Date subtraction returns days; adding an integer to a date
returns a date. Division by zero or nonfinite arithmetic gives missing
values. Person, episode and set keys and other protected columns cannot
be read or written; class-1 source names are also refused.
[Privacy](https://isglobal-brge.github.io/dsOMOPClient/articles/book-12-privacy.md)
explains those protections.

For derivation inside a new recipe, prefer the named formulas taught in
[Derived numeric
formulas](https://isglobal-brge.github.io/dsOMOPClient/articles/book-15-formulas.md).
This chapter deliberately teaches standalone mutation of an **already
assigned** table, including sequential assignments, new objects and
rollback. Those remain useful operations.

</div>

<div class="section level2">

## Prepare weight and height at the same date

BMI is weight in kilograms divided by squared height in metres. Index
each person at their first weight measurement, then select weight and
height on that date. We require the recorded kg and cm units; we do not
combine unrelated latest readings or silently substitute a height from
another day.

Look up the four inputs so that their names and IDs are visible
together:

<div id="cb10" class="sourceCode">

``` r
body_concepts <- ds.omop.concept.lookup(c(3025315L, 3036277L, 9529L, 8582L), datasources = conns)
body_concepts$pooled[c("concept_id", "concept_name")]
```

</div>

Weight is **3025315**, height **3036277**, kilogram **9529**, and
centimeter **8582**. These IDs identify the measurements and units used
below.

<div id="cb11" class="sourceCode">

``` r
weight_event <- omop_event("measurement", 3025315L)
body <- omop_study(weight_event, outputs = "baseline", baseline = list(
  weight_kg = omop_value_at_index("measurement", 3025315L,
    tolerance = c(0, 0), unit = 9529L),
  height_cm = omop_value_at_index("measurement", 3036277L,
    tolerance = c(0, 0), unit = 8582L),
  age = omop_age_at(omop_anchor(weight_event)),
  first_date = omop_date(omop_anchor(weight_event, which = "first")),
  last_date = omop_date(omop_anchor(weight_event, which = "last"))))
recipe_execute(body, out = c(baseline = "D_body"), datasources = conns)
```

</div>

These are synthetic Synthea measurements, including children. Calculated
BMI is a numeric teaching example, not an adult clinical classification.

</div>

<div class="section level2">

## Create a new object

<div id="cb12" class="sourceCode">

``` r
ds.omop.mutate("D_body", height_m = height_cm / 100,
  bmi = weight_kg / (height_m * height_m), newobj = "D_bmi", datasources = conns)
dsBaseClient::ds.summary("D_bmi$bmi", datasources = conns)
dsBaseClient::ds.numNA("D_bmi$bmi", datasources = conns)
```

</div>

The mean BMI is 22.11 kg/m² across 28 people with no missing result. The
second assignment uses the newly created `height_m`. A missing input
gives a missing BMI. `newobj = "D_bmi"` preserves `D_body`; neither
table is downloaded.

<div id="cb13" class="sourceCode">

``` r
body_columns <- dsBaseClient::ds.colnames("D_body", datasources = conns)
bmi_columns <- dsBaseClient::ds.colnames("D_bmi", datasources = conns)
setdiff(bmi_columns$site, body_columns$site)
```

</div>

`height_m` and `bmi` are the two columns added to the new table. The
source table still has its original columns.

</div>

<div class="section level2">

## Group ages with public breaks

Choose boundaries from the study design, not from private
minimum/maximum ages. These broad age bands are for teaching.
`right = FALSE` includes the lower bound and excludes the upper bound;
ages outside the range remain missing.

<div id="cb14" class="sourceCode">

``` r
ds.omop.mutate("D_bmi", age_group = cut(age, c(0, 18, 121),
  labels = c("under 18", "18 to 120"), right = FALSE),
  newobj = "D_grouped", datasources = conns)
age_counts <- dsBaseClient::ds.table("D_grouped$age_group",
  useNA = "always", datasources = conns)
age_counts$output.list$TABLES.COMBINED_all.sources_counts
```

</div>

There are 14 people under 18 and 14 aged 18–120 at their first weight.
`cut` produces text labels in this grammar, not an ordered R factor. The
table may display them alphabetically. [Chapter
14](https://isglobal-brge.github.io/dsOMOPClient/articles/book-14-labs.md)
shows how to assign an explicit factor level sequence for modelling and
display.

**Exercise:** create an adult flag using the same lower boundary of 18.

Solution — an age recode

<div id="cb15" class="sourceCode">

``` r
ds.omop.mutate("D_grouped", adult = ifelse(age >= 18, "yes", "no"),
  newobj = "D_adults", datasources = conns)
adult_counts <- dsBaseClient::ds.table("D_adults$adult", useNA = "always",
  datasources = conns)
adult_counts$output.list$TABLES.COMBINED_all.sources_counts
```

</div>

A missing age stays missing rather than becoming “no”. The 14 adults
match the 18-to-120 band; the 14 under-18s become “no”.

</div>

<div class="section level2">

## Subtract dates on the server

<div id="cb16" class="sourceCode">

``` r
ds.omop.mutate("D_bmi", span_days = last_date - first_date,
  newobj = "D_span", datasources = conns)
dsBaseClient::ds.summary("D_span$span_days", datasources = conns)
```

</div>

The mean span is 5,679.61 days and the median is 6,678 days across 28
people. This is elapsed time between first and last recorded weights, in
days. It is not age or duration under continuous observation. Exact
dates stay private.

**Exercise:** express that duration in 365-day years, retaining the days
column.

Solution — convert a duration

<div id="cb17" class="sourceCode">

``` r
ds.omop.mutate("D_span", span_years = span_days / 365,
  newobj = "D_years", datasources = conns)
dsBaseClient::ds.summary("D_years$span_years", datasources = conns)
```

</div>

The mean is 15.56 years and the median is 18.30 years. Each summary is
the day summary divided by 365. These are fixed-length units, not
completed birthdays; use `omop_age_at` for completed age.

</div>

<div class="section level2">

## Recode with case_when

Cases are checked in order. The first true condition wins. In mutate, an
unknown condition gives a missing result immediately, rather than
falling through to the default. Handle missingness explicitly when your
study needs it.

<div id="cb18" class="sourceCode">

``` r
ds.omop.mutate("D_bmi", life_stage = case_when(
  is.na(age) ~ "unknown", age < 5 ~ "young child",
  age < 18 ~ "older child", .default = "adult"),
  newobj = "D_stage", datasources = conns)
stage_counts <- dsBaseClient::ds.table("D_stage$life_stage",
  useNA = "always", datasources = conns)
stage_counts$output.list$TABLES.COMBINED_all.sources_counts
```

</div>

There are 9 young children, 5 older children and 14 adults. The declared
default applies only after the preceding conditions are false. This
recode distinguishes unknown age from a known age; it does not impute
age.

To recode a derived text category, combine both child labels as follows:

<div id="cb19" class="sourceCode">

``` r
ds.omop.mutate("D_stage", adult = case_when(
  life_stage %in% c("young child", "older child") ~ "no",
  life_stage == "unknown" ~ NA,
  .default = "yes"), newobj = "D_recoded", datasources = conns)
recode_counts <- dsBaseClient::ds.table("D_recoded$adult", useNA = "always",
  datasources = conns)
recode_counts$output.list$TABLES.COMBINED_all.sources_counts
```

</div>

These counts agree with the earlier adult flag. Here the synthetic
source has complete ages, so the missingness branch introduces no extra
category count.

</div>

<div class="section level2">

## Replace an object in place

Use the same name for `x` and `newobj` to replace that server object.
Omitting `newobj` instead generates a fresh name; it does not mean “in
place”.

<div id="cb20" class="sourceCode">

``` r
ds.omop.mutate("D_bmi", height_m = height_cm / 100,
  bmi = weight_kg / (height_m * height_m), bmi_copy = bmi,
  newobj = "D_bmi", datasources = conns)
before_columns <- dsBaseClient::ds.colnames("D_bmi", datasources = conns)
before_bmi <- dsBaseClient::ds.mean("D_bmi$bmi", type = "combine", datasources = conns)
setdiff(before_columns$site, bmi_columns$site)
```

</div>

The replacement adds `bmi_copy` to the same named object. Failed
assignments must leave the previous object usable; the next example
checks that behaviour.

</div>

<div class="section level2">

## Read the refusal messages

The following failures are intentional. First try an unknown function:

<div id="cb21" class="sourceCode">

``` r
ds.omop.mutate("D_bmi", bmi = sqrt(bmi), newobj = "D_bmi", datasources = conns)
```

</div>

`sqrt` is outside the closed grammar and is refused by the client before
a request can alter the table. Use supported arithmetic or a documented
analysis function; arbitrary R functions cannot be sent through mutate.

Next try to copy a protected key. The server refuses this column
reference:

<div id="cb22" class="sourceCode">

``` r
ds.omop.mutate("D_bmi", copied = person_id,
  newobj = "D_key_copy", datasources = conns)
```

</div>

The message refuses the protected person key. Next, a class-1 source
name is refused even as the name of a new column:

<div id="cb23" class="sourceCode">

``` r
ds.omop.mutate("D_bmi", person_source_value = "label",
  newobj = "D_blocked_copy", datasources = conns)
```

</div>

This is a blocked source/assignment name, not a request to alter its
protection. Use descriptive study-variable names for allowed derived
values.

Finally request an ordinary BMI change followed by a protected-key
overwrite in the same in-place call. The whole request must fail:

<div id="cb24" class="sourceCode">

``` r
ds.omop.mutate("D_bmi", bmi = bmi + 1, person_id = "replacement",
  newobj = "D_bmi", datasources = conns)
```

</div>

The protected-identifier message applies to person, episode and set keys
and any columns marked protected by the server. It prohibits both reads
and writes. Renaming a key is not an allowed transformation.

<div id="cb25" class="sourceCode">

``` r
after_bmi <- dsBaseClient::ds.mean("D_bmi$bmi", type = "combine", datasources = conns)
data.frame(
  State = c("Before refused change", "After refused change"),
  Mean_BMI = c(before_bmi$Global.Mean[1, "EstimatedMean"],
    after_bmi$Global.Mean[1, "EstimatedMean"]))
```

</div>

Both released means are 22.11. The earlier `bmi + 1` in the refused
request did not raise the mean by one. This aggregate check demonstrates
that the failed request left the original numeric result available.

</div>

<div class="section level2">

## Filter using a predicate

A *predicate* is a condition. Only TRUE rows survive; missing conditions
are dropped. This retains adults without using a key to target a known
person.

<div id="cb26" class="sourceCode">

``` r
ds.omop.filter("D_bmi", expr = omop_where(age >= 18),
  newobj = "D_adult_bmi", datasources = conns)
dsBaseClient::ds.summary("D_adult_bmi$bmi", datasources = conns)
dsBaseClient::ds.numNA("D_adult_bmi$bmi", datasources = conns)
```

</div>

The 14 adults have a mean BMI of 27.35 kg/m², with no missing BMI. The
subset meets the server’s distinct-person release threshold. It remains
a private table. A small or empty final subset can be refused, as
[chapter
12](https://isglobal-brge.github.io/dsOMOPClient/articles/book-12-privacy.md)
demonstrates.

A text-category predicate can select the same adults:

<div id="cb27" class="sourceCode">

``` r
ds.omop.filter("D_stage", expr = omop_where(life_stage == "adult"),
  newobj = "D_working_age", datasources = conns)
dsBaseClient::ds.summary("D_working_age$bmi", datasources = conns)
```

</div>

This category means ages 18 and over, so its summary agrees with the
preceding filter. The earlier missingness case ensures an unknown age is
not called adult.

</div>

<div class="section level2">

## Exercise: change the index setting

Bind the same template to inpatient visits and summarise the prior-visit
count. Do not alter the outpatient template in place.

Solution

<div id="cb28" class="sourceCode">

``` r
inpatient <- recipe_bind(template, setting = 9201L)
recipe_execute(inpatient, out = c(baseline = "D_param_inpatient"), datasources = conns)
inpatient_mean <- dsBaseClient::ds.mean("D_param_inpatient$prior_visits",
  type = "combine", datasources = conns)
inpatient_mean$Global.Mean
```

</div>

The mean prior-visit count is 6.29 among the inpatient entrants. This is
a separate bound recipe: its index changes which earlier visits are in
the window. There are only seven entrants, so avoid quantiles that could
expose individual values in such a small group; the mean is sufficient
for this comparison.

</div>

<div class="section level2">

## Recap

Parameters change declared inputs, shortcuts express common native
recipes, and mutate/filter operate privately on assigned tables. Each
final object still passes the server’s release checks.

**Next:** [12. What stays
private](https://isglobal-brge.github.io/dsOMOPClient/articles/book-12-privacy.md).

</div>

</div>
