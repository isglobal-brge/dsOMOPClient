# Schema Exploration

## Connect and inspect metadata

These examples use the synthetic `omop.questionnaire` resource on the
existing Opal server from [Getting
started](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.md).
Exploration returns metadata and protected aggregates; it does not
download clinical rows.

``` r
library(dsOMOPClient)
conns <- ds.omop.login("https://localhost:8443", user = "administrator",
  password = "password", resource = "omop.questionnaire", server = "site")$conns
```

Listing readers such as `ds.omop.tables()` and `ds.omop.columns()`
return a `dsomop_listing`: its named entries are the per-server frames,
so `[[1]]`, `names()` and iteration keep their usual meaning.
`$per_site` gives the same frames explicitly; `$pooled` and `$meta`
provide common metadata and the request details alongside them.

``` r
columns <- ds.omop.columns("observation", datasources = conns)
subset(columns$site, column_name %in% c("observation_concept_id",
  "value_as_concept_id", "value_as_number", "observation_date"),
  select = c(column_name, cdm_datatype, is_date, is_blocked))
```

| column\_name             | cdm\_datatype | is\_date | is\_blocked |
| :----------------------- | :------------ | :------- | :---------- |
| observation\_concept\_id | integer       | FALSE    | FALSE       |
| observation\_date        | date          | TRUE     | FALSE       |
| value\_as\_number        | float         | FALSE    | FALSE       |
| value\_as\_concept\_id   | Integer       | FALSE    | FALSE       |

The observation concept identifies a question; its value concept
identifies a coded answer. They serve different roles. A numeric storage
type for a concept ID does not make the ID a numeric measurement.

``` r
subset(columns$pooled, column_name %in% c("observation_concept_id",
  "value_as_concept_id"), select = c(column_name, cdm_datatype))
```

| column\_name             | cdm\_datatype |
| :----------------------- | :------------ |
| observation\_concept\_id | integer       |
| value\_as\_concept\_id   | Integer       |

Pooled table and column listings contain names present on every server.
A metadata field that disagrees, or is absent on one server, is `NA`;
inspect `$per_site` for the individual definitions. Vocabulary unions
retain all released metadata columns, including a fallback to the
`concept` table when a dedicated vocabulary table is absent.

Only recognized standard CDM fields and explicitly authorized extensions
are available. Schema metadata do not authorize a release: the operation
and its support are checked separately.

## Separate rows from people

``` r
ds.omop.table.stats("observation", datasources = conns)
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: both (per-server and pooled results)
    #>
    #> $site
    #> $rows
    #> [1] 70
    #>
    #> $persons
    #> [1] 20
    #>
    #>
    #> $pooled: the same as $site (one server)

The row band begins at 70 while the person band begins at 20. A person
can contribute several answers. These are bands, not exact counts.

Most aggregate readers return a `dsomop_result`, with `$per_site`, an
optional `$pooled` result (`type = "combine"` or `"both"`) and `$meta`.
A split `as.data.frame()` view stacks the released site results with a
`server` column; a combined view converts the pooled result. Scalar
summaries convert as well as tables. Composite summaries retain nested
parts as list columns.

``` r
weight <- ds.omop.column.stats("measurement", "value_as_number",
  concept_id = 950002L, type = "both", datasources = conns)
as.data.frame(weight)
```

| n\_total | mean | n\_persons | n\_missing |      sd | n\_distinct | n\_distinct\_max | n\_distinct\_sum | n\_distinct\_basis                                                                                                                                                                      |
| -------: | ---: | ---------: | ---------: | ------: | ----------: | ---------------: | ---------------: | :-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
|       60 |   81 |         35 |          0 | 15.3362 |          NA |                4 |                4 | Cross-site overlap is unknown: n\_distinct is NA; n\_distinct\_max is a lower bound and n\_distinct\_sum an upper bound. Both bounds are NA unless every site released its cardinality. |

Numeric summaries use one within-person mean per contributor. Their mean
and sample standard deviation have different minimum-support floors. Raw
minima, maxima and quantiles are absent; quantiles and histograms have
separate gates. Check the unit before treating a concept’s values as one
scale.

``` r
ds.omop.value.counts("measurement", "unit_concept_id", concept_id = 950002L,
  datasources = conns)
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: both (per-server and pooled results)
    #>
    #> $site
    #>   value  n n_persons concept_name
    #> 1  9529 60        35     kilogram
    #>
    #> $pooled: the same as $site (one server)

Here the weight records use kilogram, concept **9529**. The unit is a
coded category, not a second numeric measure.

``` r
categorical <- ds.omop.column.stats("person", "gender_concept_id",
  type = "both", datasources = conns)
as.data.frame(categorical)
```

| n\_total | n\_persons | n\_missing | n\_distinct | n\_distinct\_max | n\_distinct\_sum | n\_distinct\_basis                                                                                                                                                                      |
| -------: | ---------: | ---------: | ----------: | ---------------: | ---------------: | :-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
|       45 |         45 |          0 |          NA |                2 |                2 | Cross-site overlap is unknown: n\_distinct is NA; n\_distinct\_max is a lower bound and n\_distinct\_sum an upper bound. Both bounds are NA unless every site released its cardinality. |

Categorical summaries retain their count fields without an inapplicable
mean. Pooled `n_distinct` is `NA`: site cardinalities do not identify
their overlap. `n_distinct_max` is a lower bound and `n_distinct_sum` an
upper bound; both are unavailable if any site withheld its cardinality.
`n_distinct_basis` explains that interpretation. These examples use one
connection; the same return shapes apply to a federation.

## Rank concepts by released support

``` r
ds.omop.concept.prevalence("observation", metric = "persons", top_n = 5L,
  datasources = conns)
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: split (per-server results)
    #>
    #> $site
    #>   concept_id       concept_name n_persons n_records
    #> 1     900001 Education question        20        45
    #> 2     900002     Fever question        20        20

The server suppresses small cells before sorting by released count bands
and the public concept key. Ties within a band do not reveal exact
rankings. For demographics, name the person concept column explicitly:

``` r
ds.omop.concept.prevalence("person", concept_col = "gender_concept_id",
  datasources = conns)
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: split (per-server results)
    #>
    #> $site
    #>   concept_id concept_name n_persons n_records
    #> 1       8507         MALE        25        25
    #> 2       8532       FEMALE        20        20

Use the cause column for death records, and keep it separate from the
presence of a recorded death:

``` r
ds.omop.concept.prevalence("death", concept_col = "cause_concept_id",
  datasources = conns)
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: split (per-server results)
    #>
    #> $site
    #>   concept_id          concept_name n_persons n_records
    #> 1     900201 Myocardial infarction        20        20
    #> 2     900202             Pneumonia        10        10

`global = TRUE` combines person-bearing CDM tables into one re-gated
ranking. Pagination operates on that protected ranking:

``` r
ds.omop.concept.prevalence(global = TRUE, top_n = 3L, offset = 0L,
  datasources = conns)
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: split (per-server results)
    #>
    #> $site
    #>   concept_id                 concept_name n_persons n_records     source_table
    #> 1     950001 Questionnaire study medicine        35        35    drug_exposure
    #> 2     950002  Body weight (questionnaire)        35        60      measurement
    #> 3       9202             Outpatient Visit        35        35 visit_occurrence

Use `offset = 3L` for the next page. A missing row is not evidence that
no person has that concept.

## Read value counts and completeness

``` r
counts <- ds.omop.value.counts("observation", "value_as_concept_id",
  concept_id = 900001L, type = "both", datasources = conns)
as.data.frame(counts)
```

| value  |  n | n\_persons | concept\_name        |
| :----- | -: | ---------: | :------------------- |
| 900101 | 20 |         20 | Secondary education  |
| 900102 | 20 |         20 | University education |

Pooled count frames keep `n` and any released `n_persons` column. A
missing person count at a contributing server makes that pooled count
`NA`; it never becomes a partial sum presented as complete. Tables
without a person column have record counts only. Counts are protected
independently of vocabulary labels, which describe public concepts
without proving their presence.

``` r
ds.omop.missingness("measurement", columns = "value_as_number",
  datasources = conns)
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: split (per-server results)
    #>
    #> $site
    #>       column_name missing_rate n_total n_missing
    #> 1 value_as_number            0      35         0

Missing numeric values and an empty table are different conditions.
Clinical and results tables need a reviewed route to `person_id`;
repeated event rows are not treated as independent people.

``` r
ds.omop.value.histogram("measurement", "value_as_number",
  concept_id = 950002L, bins = 3L, datasources = conns)
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: split (per-server results)
    #>
    #> $site
    #>   bin_start   bin_end count
    #> 1  63.00000  75.33333    10
    #> 2  75.33333  87.66667    10
    #> 3  87.66667 100.00000    10

The histogram is its own protected release. Do not reconstruct hidden
bins from an unrelated total or replace a withheld response with zero.

## Scope exploration to a cohort

The practice resource already contains cohort **1**, with two
questionnaire groups. A `cohort` argument also accepts a handle returned
by `ds.omop.cohort.create()`, `ds.omop.cohort.combine()` or
`ds.omop.cohort.from_table()`, or an approved server-side cohort table
name.

``` r
ds.omop.concept.prevalence("observation", cohort = 1L,
  datasources = conns)
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: split (per-server results)
    #>
    #> $site
    #>   concept_id       concept_name n_persons n_records
    #> 1     900001 Education question        10        20
    #> 2     900002     Fever question        10        10

This changes the population before calculating support. A cohort’s size
does not establish support for every value or subgroup within it. See
[Cohort
Management](https://isglobal-brge.github.io/dsOMOPClient/articles/v03_cohorts.md)
for constructing reusable cohorts.

## Work with published recipe outputs

The following recipe assigns age and sex at the first eligible
outpatient visit. Its codebook describes columns without revealing
patient values:

``` r
baseline <- omop_study(omop_event("visit_occurrence", 9202L),
  outputs = "baseline", baseline = list(age = omop_age(), sex = omop_sex()))
published <- recipe_execute(baseline, out = c(baseline = "D_baseline"),
  datasources = conns)
recipe_codebook(published)[[1]]$columns[c("name", "r_type")]
```

| name            | r\_type   |
| :-------------- | :-------- |
| row\_id         | character |
| cohort\_row\_id | character |
| person\_id      | character |
| age             | integer   |
| sex             | factor    |

Verbs operate on server-side symbols and retain protected keys.
Filtering and selecting columns create another protected table:

``` r
ds.omop.filter("D_baseline", var = "sex", op = "==", value = "F",
  newobj = "D_women", datasources = conns)
ds.omop.select("D_women", cols = c("age", "sex"),
  newobj = "D_selected", datasources = conns)
dsBaseClient::ds.mean("D_selected$age", type = "combine",
  datasources = conns)$Global.Mean
```

|                 | EstimatedMean | Nmissing | Nvalid | Ntotal |
| :-------------- | ------------: | -------: | -----: | -----: |
| studiesCombined |            30 |        0 |     14 |     14 |

The mean describes the retained population. Filtering rechecks final
support; duplicating rows with a join or row bind cannot inflate
distinct-person support or loosen the observation-count density rule.
Concept columns remain factors even when labels are shown as IDs. Use
`ds.omop.table()` for their protected counts and the codebook to
interpret their levels.

`ds.omop.merge()` joins published tables on their protected person key;
`ds.omop.bind_rows()` stacks compatible tables. Both can repeat a
person’s rows, so choose the intended grain before applying an
analysis method. See [Reusable studies and standalone
verbs](https://isglobal-brge.github.io/dsOMOPClient/articles/book-11-parameters.md).

## Record the schema used

``` r
comparison <- ds.omop.compare(datasources = conns)
comparison$common_tables
```

    #>  [1] "person"             "observation_period" "visit_occurrence"
    #>  [4] "drug_exposure"      "measurement"        "observation"
    #>  [7] "death"              "cdm_source"         "concept"
    #> [10] "vocabulary"         "concept_ancestor"   "cohort"

For several connections, also inspect `server_only` and `column_diffs`
before assuming identical schemas. Save a snapshot with the study
record:

``` r
snapshot <- ds.omop.snapshot(datasources = conns)
saveRDS(snapshot, "schema-snapshot.rds")
```

A snapshot records schema metadata. It neither downloads source rows nor
establishes that a later database contains the same people or events.
