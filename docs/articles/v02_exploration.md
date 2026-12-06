<div id="main" class="col-md-9" role="main">

# Schema Exploration

<div class="section level2">

## Connect and inspect metadata

These examples use the synthetic `omop.questionnaire` resource on the
existing Opal server from [Getting
started](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.md).
Exploration returns metadata and protected aggregates; it does not
download clinical rows.

<div id="cb1" class="sourceCode">

``` r
library(dsOMOPClient)
conns <- ds.omop.login("https://localhost:8443", user = "administrator",
  password = "password", resource = "omop.questionnaire", server = "site")$conns
```

</div>

Listing readers such as `ds.omop.tables()` and `ds.omop.columns()`
return a `dsomop_listing`: its named entries are the per-server frames,
so `[[1]]`, `names()` and iteration keep their usual meaning.
`$per_site` gives the same frames explicitly; `$pooled` and `$meta`
provide common metadata and the request details alongside them.

<div id="cb2" class="sourceCode">

``` r
columns <- ds.omop.columns("observation", datasources = conns)
subset(columns$site, column_name %in% c("observation_concept_id",
  "value_as_concept_id", "value_as_number", "observation_date"),
  select = c(column_name, cdm_datatype, is_date, is_blocked))
```

</div>

The observation concept identifies a question; its value concept
identifies a coded answer. They serve different roles. A numeric storage
type for a concept ID does not make the ID a numeric measurement.

<div id="cb3" class="sourceCode">

``` r
subset(columns$pooled, column_name %in% c("observation_concept_id",
  "value_as_concept_id"), select = c(column_name, cdm_datatype))
```

</div>

Pooled table and column listings contain names present on every server.
A metadata field that disagrees, or is absent on one server, is `NA`;
inspect `$per_site` for the individual definitions. Vocabulary unions
retain all released metadata columns, including a fallback to the
`concept` table when a dedicated vocabulary table is absent.

Only recognized standard CDM fields and explicitly authorized extensions
are available. Schema metadata do not authorize a release: the operation
and its support are checked separately.

</div>

<div class="section level2">

## Separate rows from people

<div id="cb4" class="sourceCode">

``` r
ds.omop.table.stats("observation", datasources = conns)
```

</div>

One person can contribute several answers, so the record count exceeds
the person count. Released counts are exact after the whole table passes
the checks.

Most aggregate readers return a `dsomop_result`, with `$per_site`, an
optional `$pooled` result (`type = "combine"` or `"both"`) and `$meta`.
A split `as.data.frame()` view stacks the released site results with a
`server` column; a combined view converts the pooled result. Scalar
summaries convert as well as tables. Composite summaries retain nested
parts as list columns.

<div id="cb5" class="sourceCode">

``` r
weight <- ds.omop.column.stats("measurement", "value_as_number",
  concept_id = 950002L, type = "both", datasources = conns)
as.data.frame(weight)
```

</div>

Numeric summaries use one within-person mean per contributor. Their mean
and sample standard deviation have different minimum-support floors. Raw
minima, maxima and quantiles are absent; quantiles and histograms have
separate gates. Check the unit before treating a concept’s values as one
scale.

<div id="cb6" class="sourceCode">

``` r
ds.omop.value.counts("measurement", "unit_concept_id", concept_id = 950002L,
  datasources = conns)
```

</div>

Here the weight records use kilogram, concept **9529**. The unit is a
coded category, not a second numeric measure.

<div id="cb7" class="sourceCode">

``` r
categorical <- ds.omop.column.stats("person", "gender_concept_id",
  type = "both", datasources = conns)
as.data.frame(categorical)
```

</div>

Categorical summaries retain their count fields without an inapplicable
mean. Pooled `n_distinct` is `NA`: site cardinalities do not identify
their overlap. `n_distinct_max` is a lower bound and `n_distinct_sum` an
upper bound; both are unavailable if any site withheld its cardinality.
`n_distinct_basis` explains that interpretation. These examples use one
connection; the same return shapes apply to a federation.

</div>

<div class="section level2">

## Rank concepts by released support

<div id="cb8" class="sourceCode">

``` r
ds.omop.concept.prevalence("observation", metric = "persons", top_n = 5L,
  datasources = conns)
```

</div>

The server checks the whole table before sorting by released counts and
the public concept key. Ties are resolved by that public key. For
demographics, name the person concept column explicitly:

<div id="cb9" class="sourceCode">

``` r
ds.omop.concept.prevalence("person", concept_col = "gender_concept_id",
  datasources = conns)
```

</div>

Use the cause column for death records, and keep it separate from the
presence of a recorded death:

<div id="cb10" class="sourceCode">

``` r
ds.omop.concept.prevalence("death", concept_col = "cause_concept_id",
  datasources = conns)
```

</div>

`global = TRUE` combines person-bearing CDM tables into one re-gated
ranking. Pagination operates on that protected ranking:

<div id="cb11" class="sourceCode">

``` r
ds.omop.concept.prevalence(global = TRUE, top_n = 3L, offset = 0L,
  datasources = conns)
```

</div>

Use `offset = 3L` for the next page. A missing row is not evidence that
no person has that concept.

</div>

<div class="section level2">

## Read value counts and completeness

<div id="cb12" class="sourceCode">

``` r
counts <- ds.omop.value.counts("observation", "value_as_concept_id",
  concept_id = 900001L, type = "both", datasources = conns)
as.data.frame(counts)
```

</div>

Pooled count frames keep `n` and any released `n_persons` column. A
missing person count at a contributing server makes that pooled count
`NA`; it never becomes a partial sum presented as complete. Tables
without a person column have record counts only. Counts are protected
independently of vocabulary labels, which describe public concepts
without proving their presence.

<div id="cb13" class="sourceCode">

``` r
ds.omop.missingness("measurement", columns = "value_as_number",
  datasources = conns)
```

</div>

Missing numeric values and an empty table are different conditions.
Clinical and results tables need a reviewed route to `person_id`;
repeated event rows are not treated as independent people.

<div id="cb14" class="sourceCode">

``` r
ds.omop.value.histogram("measurement", "value_as_number",
  concept_id = 950002L, bins = 3L, datasources = conns)
```

</div>

The histogram is its own aggregate result. Do not reconstruct hidden
bins from an unrelated total or replace a withheld response with zero.

</div>

<div class="section level2">

## Scope exploration to a cohort

The practice resource already contains cohort **1**, with two
questionnaire groups. A `cohort` argument also accepts a handle returned
by `ds.omop.cohort.create()`, `ds.omop.cohort.combine()` or
`ds.omop.cohort.from_table()`, or an approved server-side cohort table
name.

<div id="cb15" class="sourceCode">

``` r
ds.omop.concept.prevalence("observation", cohort = 1L,
  datasources = conns)
```

</div>

This changes the population before calculating support. A cohort’s size
does not establish support for every value or subgroup within it. See
[Cohort
Management](https://isglobal-brge.github.io/dsOMOPClient/articles/v03_cohorts.md)
for constructing reusable cohorts.

</div>

<div class="section level2">

## Work with published recipe outputs

The following recipe assigns age and sex at the first eligible
outpatient visit. Its codebook describes columns without revealing
patient values:

<div id="cb16" class="sourceCode">

``` r
baseline <- omop_study(omop_event("visit_occurrence", 9202L),
  outputs = "baseline", baseline = list(age = omop_age(), sex = omop_sex()))
published <- recipe_execute(baseline, out = c(baseline = "D_baseline"),
  datasources = conns)
recipe_codebook(published)[[1]]$columns[c("name", "r_type")]
```

</div>

Verbs operate on server-side symbols and retain protected keys.
Filtering and selecting columns create another protected table:

<div id="cb17" class="sourceCode">

``` r
ds.omop.filter("D_baseline", var = "sex", op = "==", value = "F",
  newobj = "D_women", datasources = conns)
ds.omop.select("D_women", cols = c("age", "sex"),
  newobj = "D_selected", datasources = conns)
dsBaseClient::ds.mean("D_selected$age", type = "combine",
  datasources = conns)$Global.Mean
```

</div>

The mean describes the retained population. Filtering rechecks final
support; duplicating rows with a join or row bind cannot inflate
distinct-person support or loosen the observation-count density rule.
Concept columns remain factors even when labels are shown as IDs. Use
`ds.omop.table()` for their protected counts and the codebook to
interpret their levels.

`ds.omop.merge()` joins published tables on their protected person key;
`ds.omop.bind_rows()` stacks compatible tables. Both can repeat a
person’s rows, so choose the intended grain before applying an analysis
method. See [Reusable studies and standalone
verbs](https://isglobal-brge.github.io/dsOMOPClient/articles/book-11-parameters.md).

</div>

<div class="section level2">

## Record the schema used

<div id="cb18" class="sourceCode">

``` r
comparison <- ds.omop.compare(datasources = conns)
comparison$common_tables
```

</div>

For several connections, also inspect `server_only` and `column_diffs`
before assuming identical schemas. Save a snapshot with the study
record:

<div id="cb19" class="sourceCode">

``` r
snapshot <- ds.omop.snapshot(datasources = conns)
saveRDS(snapshot, "schema-snapshot.rds")
```

</div>

A snapshot records schema metadata. It neither downloads source rows nor
establishes that a later database contains the same people or events.

</div>

</div>
