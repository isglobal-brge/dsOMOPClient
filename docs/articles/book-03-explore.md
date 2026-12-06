<div id="main" class="col-md-9" role="main">

# 3. Exploring the CDM

<div class="learn-box">

**What you will learn**

Find the right fields, distinguish rows from people, and check numeric
coverage.

</div>

**You need:** the client packages and the Opal login from [Getting
started](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.md).
This chapter uses `omop.gibleed`.

<div class="section level2">

## Start this chapter

<div id="cb1" class="sourceCode">

``` r
library(dsOMOPClient)
conns <- ds.omop.login("https://localhost:8443", user = "administrator",
  password = "password", resource = "omop.gibleed", server = "site")$conns
```

</div>

</div>

<div class="section level2">

## Read metadata before selecting records

A table’s schema describes its fields, even when the table is empty. The
metadata returned by `ds.omop.columns()` help you decide which field to
use. We display only the rows and columns needed for each decision.

In a federation, `columns$pooled` lists the columns present on every
server. Metadata that differs between servers, or is missing from one,
is `NA` in that view. Inspect `columns$per_site` for the individual
definitions.

| Metadata                    | How to read it                                                                                           |
|:----------------------------|:---------------------------------------------------------------------------------------------------------|
| `cdm_datatype`, `is_date`   | The field’s expected type and whether it represents a date.                                              |
| `is_blocked`                | The field is unavailable for analytical extraction, for example free text or a source value.             |
| `is_quasi_identifier`       | Values such as dates and ages could help identify someone; they remain private and releases are checked. |
| `concept_role`, `fk_domain` | Whether a code is a standard target or source code, and which kind of concept it should reference.       |
| `is_extension`              | The field is an addition to the standard CDM schema.                                                     |
| `is_untyped_identifier`     | The field looks like an identifier but has no recognised standard role.                                  |
| `is_sensitive`              | The field is flagged as sensitive, for example free text or an original source value.                    |
| `semantic_class`            | The kind of field, such as `concept` or `ordinary`; this alone does not determine what can be released.  |

A FALSE flag is not permission to download rows. These flags describe
fields; the server also checks the operation and the support for each
result.

</div>

<div class="section level2">

## Separate what was observed from its value

<div id="cb2" class="sourceCode">

``` r
columns <- ds.omop.columns("observation", datasources = conns)
subset(columns$site, column_name %in% c("observation_concept_id", "value_as_concept_id",
  "value_as_number", "value_as_string", "observation_date"),
  select = c(column_name, cdm_datatype, is_date, is_blocked))
```

</div>

`observation_concept_id` identifies what was observed; in a
questionnaire it identifies the question. `value_as_concept_id` holds a
coded value or answer, and `value_as_number` a numeric value.
`value_as_string` is blocked free text. Selecting the observation and
choosing its value field are separate decisions.

<div id="cb3" class="sourceCode">

``` r
ds.omop.table.stats("observation", datasources = conns)
```

</div>

One person can contribute several observations, so the record count
exceeds the person count. GiBleed’s observations describe allergies and
histories, not education answers. The questionnaire chapters use a
separate dataset.

</div>

<div class="section level2">

## Find the visit date and setting

<div id="cb4" class="sourceCode">

``` r
columns <- ds.omop.columns("visit_occurrence", datasources = conns)
subset(columns$site, column_name %in% c("visit_start_date", "visit_end_date",
  "visit_concept_id", "visit_type_concept_id"),
  select = c(column_name, cdm_datatype, is_date, is_blocked))
```

</div>

`visit_start_date` is when the visit started. `visit_concept_id`
describes its setting, such as inpatient or outpatient.
`visit_type_concept_id` describes where the record came from; use the
setting field to select inpatient visits.

<div id="cb5" class="sourceCode">

``` r
ds.omop.table.stats("visit_occurrence", datasources = conns)
```

</div>

Repeated visits explain why the record count exceeds the person count; a
visit count is not a study sample size.

</div>

<div class="section level2">

## Exercise 1: a coded cause does not guarantee a death record

Find the coded cause and death date. Then check whether the server can
release a count of deaths.

Solution

<div id="cb6" class="sourceCode">

``` r
columns <- ds.omop.columns("death", datasources = conns)
subset(columns$site, column_name %in% c("death_date", "cause_concept_id", "cause_source_value"),
  select = c(column_name, cdm_datatype, is_date, is_blocked))
```

</div>

`cause_concept_id` is the coded cause. `cause_source_value` is the
original source code, for example an ICD code, and is blocked here. The
date field’s existence does not establish that any deaths were recorded.

<div id="cb7" class="sourceCode">

``` r
ds.omop.table.stats("death", datasources = conns)
```

</div>

The empty response contains no count. The public GiBleed source has an
empty death table; through DataSHIELD alone this response could also
mean a small withheld count. Treat it as unavailable, rather than
asserting zero deaths.

</div>

<div class="section level2">

## Exercise 2: distinguish dispensing from visits

Find the drug exposure dates and supply duration. Does supply duration
establish that somebody took the medicine every day?

Solution

<div id="cb8" class="sourceCode">

``` r
columns <- ds.omop.columns("drug_exposure", datasources = conns)
subset(columns$site, column_name %in% c("drug_exposure_start_date",
  "drug_exposure_end_date", "days_supply"),
  select = c(column_name, cdm_datatype, is_date, is_blocked))
```

</div>

The two dates delimit the recorded exposure and `days_supply` describes
the supplied duration. These prescribing or dispensing fields do not
prove ingestion. They answer a different question from a visit start
date.

</div>

<div class="section level2">

## Exercise 3: test numeric coverage

Does the presence of a measurement table and a `value_as_number` column
guarantee that lab values can be analysed? Check the column itself.

Solution

<div id="cb9" class="sourceCode">

``` r
ds.omop.table.stats("measurement", datasources = conns)
```

</div>

The public GiBleed data have 44,053 measurement rows. The released
record count is exact after the table and distinct-person checks pass.

<div id="cb10" class="sourceCode">

``` r
ds.omop.column.stats("measurement", "value_as_number", datasources = conns)
```

</div>

`n_missing` equals `n_persons`: the public GiBleed data contain no
numeric lab values. `n_distinct = 0` confirms that no distinct numeric
values are available. Use Synthea27Nj for the lab lessons and check the
chosen lab and unit.

For a combined view, use `type = "both"` and convert the result with
`as.data.frame()`. Column summaries retain their released count fields
for numeric and categorical columns. The exact cross-site `n_distinct`
is `NA`: `n_distinct_max` is a lower bound and `n_distinct_sum` an upper
bound, because the sites’ distinct counts do not reveal their overlap. A
suppressed site cardinality makes both bounds unavailable. Value-count
frames retain `n_persons` wherever a site releases it; an unavailable
contributing count stays `NA` in the pooled result.

<div id="cb11" class="sourceCode">

``` r
counts <- ds.omop.value.counts("person", "gender_concept_id",
  type = "both", datasources = conns)
as.data.frame(counts)
```

</div>

The combined frame keeps both record and person counts. This resource
has one row per person, so those two counts agree.

</div>

<div class="section level2">

## Recap

A schema tells you which fields exist. Protected counts describe their
support. Neither a large row count nor a numeric field guarantees usable
lab values.

**Next:** [4. Finding the concept IDs you
need](https://isglobal-brge.github.io/dsOMOPClient/articles/book-04-vocabulary.md).

</div>

</div>
