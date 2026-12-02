# 26\. OHDSI results, quality checks and cohort exchange

**What you will learn**

Read reviewed OHDSI results, interpret protected data-quality checks,
exchange ATLAS cohorts and inspect which parts of a Strategus study can
run.

**You need:** the localhost Opal session with `omop.questionnaire_ohdsi`
and `conns` from
[chapter 25](https://isglobal-brge.github.io/dsOMOPClient/articles/book-25-analyses.md).
For the local file examples, save the [visit
cohort](https://isglobal-brge.github.io/dsOMOPClient/articles/book-files/visit-cohort.json)
as `visit-cohort.json` and the [study
specification](https://isglobal-brge.github.io/dsOMOPClient/articles/book-files/study.json)
as `study.json` in your working directory. Both are small teaching
definitions, with no patient records.

## Discover precomputed results

The unified catalogue can compute protected native analyses. The
Achilles and OHDSI readers below instead read reviewed **existing result
tables** attached to the resource. They do not launch the upstream
tools.

``` r
ds.omop.achilles.status(datasources = conns)
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: split (per-server results)
    #>
    #> $site
    #> $available
    #> [1] TRUE
    #>
    #> $tables
    #> [1] "achilles_analysis" "achilles_results"
    #>
    #> $n_analyses
    #> [1] 48
    #>
    #> $n_heel_warnings
    #> [1] NA
    #>
    #> $has_analysis_table
    #> [1] TRUE

Availability identifies the tables the reader can see. It does not
certify their age, producer or study definition. `n_analyses` counts
reviewed definitions that these table types can serve, not analyses
populated in this database. The number of fired Heel warnings is
unavailable.

``` r
ds.omop.achilles.results(analysis_ids = 1L, datasources = conns)
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: both (per-server and pooled results)
    #>
    #> $site
    #>   analysis_id stratum_1 stratum_2 stratum_3 stratum_4 stratum_5 count_value
    #> 1           1      <NA>      <NA>      <NA>      <NA>      <NA>          45
    #>
    #> $pooled: the same as $site (one server)

Analysis 1 is the precomputed person count, released with its count
protection. `ds.omop.achilles.catalog()` describes available result
analyses; `ds.omop.achilles.analyses()` lists registered definitions.
Precomputed readers have their own reviewed allowlist. A definition
available through `ds.omop.analysis.run()` need not be readable from an
arbitrary precomputed table. Distribution readers also mask unsupported
statistics; Heel’s local diagnostic text is controller-only.

``` r
inventory <- ds.omop.ohdsi.tables(datasources = conns)
inventory$per_site[[1]][c("table_name", "tool_name", "schema_status")]
```

| table\_name   | tool\_name        | schema\_status |
| :------------ | :---------------- | :------------- |
| cm\_result    | CohortMethod      | supported      |
| cohort\_count | CohortDiagnostics | supported      |

``` r
counts <- ds.omop.ohdsi.results("cohort_count", datasources = conns)
counts
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: split (per-server results)
    #>
    #> $site
    #>   cohort_id cohort_entries cohort_subjects database_id
    #> 1         1             20              20  database_1

Read `cohort_subjects` as people and `cohort_entries` as entries. One
person can have several entries. The reader validates the complete
table’s identities and support before selecting released columns;
requesting fewer columns cannot remove a required support check. Keep
database and study identifiers when combining exports;
[chapter 31](https://isglobal-brge.github.io/dsOMOPClient/articles/book-31-interoperability.md)
works through this.

## Ask one data-quality question

DQD-style checks cover completeness, conformance and plausibility using
fixed check IDs and thresholds. Start with one question, rather than
requesting every check on a large database.

``` r
quality <- ds.omop.dqd(check_id = "field_isrequired_person_gender_concept_id",
  conns = conns)
quality$per_site[[1]][c("check_id", "status", "violated", "denominator",
  "percent_low", "percent_high", "decision")]
```

| check\_id                                      | status   | violated | denominator | percent\_low | percent\_high | decision |
| :--------------------------------------------- | :------- | -------: | ----------: | -----------: | ------------: | :------- |
| field\_isrequired\_person\_gender\_concept\_id | released |       10 |          45 |        20.41 |         28.57 | fail     |

The teaching resource has 12 missing sex values among 48 people. Both
the violating group and its complement need enough distinct people.
Released counts are banded, so the percentage is an **interval**. A
decision is `fail` or `pass` only when the entire interval lies on the
corresponding side of the threshold; otherwise it is indeterminate. This
check’s threshold is 0%, below the whole 20.41–28.57% interval. A
suppressed row has no decision bit.

The denominator shown is derived from protected components. Do not treat
it as an exact database size or recompute an exact failure percentage
from it. Zero failures are also suppressed under this contract;
suppression is not a clean bill of health. Orphan records or ambiguous
ownership can prevent release.

``` r
ds.omop.dqd(check_id = "table_cdmtable_person", conns = conns)$per_site[[1]][
  c("check_id", "status", "violated", "decision")]
```

| check\_id               | status     | violated | decision |
| :---------------------- | :--------- | -------: | :------- |
| table\_cdmtable\_person | structural |       NA | pass     |

A structural pass says the table exists. It says nothing about its
patients. Other fixed statuses identify missing schema, unsupported
predicates or the absence of a person-support basis. These checks do not
return failing records and are not pooled across sites. Checks involving
source values or true source concepts return `not_served_source_field`
without statistics from those fields. `ds.omop.dqd()` uses the argument
`conns`; the other readers in this chapter accept `datasources`.

## Check an ATLAS cohort before importing

ATLAS exports cohort expressions in Circe JSON. The teaching file
selects the first outpatient visit per person, ending on that visit’s
end date, with no prior-observation requirement. Check the actual file,
because support depends on its clauses, not just its event domain.

``` r
check <- recipe_circe_check("visit-cohort.json", direction = "import")
check[c("supported", "issues")]
```

    #> $supported
    #> [1] TRUE
    #>
    #> $issues
    #> [1] path        construct   reason_code remedy
    #> <0 rows> (or 0-length row.names)

The checker is local. Supported clauses include staged first/last/all
selection, many nested inclusion groups, explicit observation
requirements, censoring and era collapse. Unknown or unrepresentable
clauses are refused with structural paths; source strings, unsupported
correlated criteria and unsupported custom eras are not silently
dropped.

``` r
entry <- recipe_import_circe("visit-cohort.json", id = "visitors")
visitors <- omop_recipe(populations = list(entry),
  outputs = omop_output("members", rows = "visitors", format = "membership"))
recipe_explain(visitors, offline = TRUE)
```

    #> Recipe overview
    #> Produces: 'members': cohort membership.
    #> Data: visit_occurrence.
    #> Population: 'visitors': people indexed by event 'outpatient_visits_visit_occurrence' (all).
    #> Privacy: patient rows stay on each server. Final outputs must pass its minimum-person rule; small results may be refused or suppressed. Further summaries keep their own disclosure checks.
    #> Use detail = "semantics" for variables, time windows and all rules.

The importer returns a population. We put it in a recipe and choose a
membership output. Importing does not read patients; execution creates a
private table.

``` r
recipe_execute(visitors, out = c(members = "D_atlas_visitors"), datasources = conns)
dsBaseClient::ds.dim("D_atlas_visitors", datasources = conns)
```

    #> $`dimensions of D_atlas_visitors in site`
    #> [1] 36  6
    #>
    #> $`dimensions of D_atlas_visitors in combined studies`
    #> [1] 36  6

There are 36 first-visit episodes in this resource. The remaining 12
people have no visit. Circe’s selection stages and collapse rules travel
with the imported population; replacing them with a superficially
similar native first-event definition can change eligibility.

``` r
recipe_export_circe(visitors, population_id = "visitors", file = "reviewed-cohort.json")
recipe_circe_check("reviewed-cohort.json", direction = "import")$supported
```

    #> [1] TRUE

The exported file passes the same import check. This checks the selected
`visitors` population. Checking a whole recipe with `direction =
"export"` also checks its other populations, including the implicit
`base` population, which need not have an exact Circe representation.

Supported edits are translated back from the executable recipe. An
unsupported native edit refuses export instead of returning stale
original JSON. Concept sets can be exchanged separately with
`recipe_import_concept_sets()` and `recipe_export_concept_sets()`; keep
descendant, mapped and exclusion flags.

## Reuse a PhenotypeLibrary definition

For this example, put the public definition
[10.json](https://isglobal-brge.github.io/dsOMOPClient/articles/book-files/phenotypes/10.json)
and its
[manifest](https://isglobal-brge.github.io/dsOMOPClient/articles/book-files/phenotypes/manifest.json)
in a local `phenotypes` directory. The [licence and source
note](https://isglobal-brge.github.io/dsOMOPClient/articles/book-files/phenotypes/README.md)
identify the snapshot. This definition concerns nausea or vomiting; it
is unrelated to the questionnaire’s first-visit example.

``` r
phenotype <- recipe_load_phenotype(10L, source = "phenotypes")
recipe_explain(phenotype, offline = TRUE)
```

    #> Recipe overview
    #> Produces: 'pl_10': cohort membership.
    #> Data: condition_occurrence; observation.
    #> Population: 'pl_10': people indexed by any of (event 'nausea_or_vomiting_dx', event 'nausea_or_vomiting_obs') (all).
    #> Privacy: patient rows stay on each server. Final outputs must pass its minimum-person rule; small results may be refused or suppressed. Further summaries keep their own disclosure checks.
    #> Use detail = "semantics" for variables, time windows and all rules.

The manifest pins the source and hashes. The loader checks every
requested ID and translates its Circe clauses. SQL-only definitions and
unsupported clauses fail explicitly; a multi-ID load does not silently
omit a failed definition. If PhenotypeLibrary is installed locally,
`recipe_load_phenotype(10L)` reads its packaged definitions. A
successful load establishes a valid definition, not the presence of
eligible patients or clinical validity for your study.

## Inspect a Strategus specification before execution

The teaching specification reuses the outpatient cohort and requests
cohort generation plus inclusion statistics.

``` r
study <- recipe_read_strategus("study.json", prefix = "visits")
study$coverage[c("module", "status", "analysis")]
```

| module                | status    | analysis                                       |
| :-------------------- | :-------- | :--------------------------------------------- |
| CohortDefinitions     | supported |                                                |
| CohortGeneratorModule | supported |                                                |
| CohortGeneratorModule | supported | dsomop:ohdsi.cohort\_diagnostics.cohort\_count |
| CohortGeneratorModule | unserved  |                                                |

``` r
study$unserved[c("path", "reason")]
```

| path                                                                   | reason                                                                              |
| :--------------------------------------------------------------------- | :---------------------------------------------------------------------------------- |
| $.moduleSpecifications\[1\].settings.generateStats.inclusionStatistics | Upstream per-inclusion-rule statistics are not generated; cohort counts are served. |

The supported cohort and count work is listed, together with the
unserved inclusion statistics. Other specifications can map selected
Characterization and incidence jobs to protected native analyses. Such a
mapping uses the declared native estimand; it does not promise all
upstream module behavior. Custom models, unsupported risk settings and
other unserved work stay visible.

``` r
run <- recipe_run_strategus(study, unsupported = "report", datasources = conns)
run$results
```

    #> $analysis_1
    #> <dsomop_result>
    #> Servers: site
    #> Type: both (per-server and pooled results)
    #>
    #> $site
    #>   cohort_subjects cohort_entries
    #> 1              35             35
    #>
    #> $pooled: the same as $site (one server)
    #>
    #> Protection:
    #>   all servers: standard DataSHIELD controls
    #>   Standard DataSHIELD disclosure controls: small cells are removed, counts are banded and statistics need enough persons.

We deliberately chose partial execution after inspecting the unserved
list. The result contains protected counts and server table handles,
never cohort rows. Retain `run$coverage` and `run$unserved` with the
study record.

## Exercise: require complete coverage

How can you stop this specification before any server work if it
contains an unserved request?

Solution

``` r
recipe_run_strategus(study, unsupported = "error", datasources = conns)
```

    #> Error:
    #> ! Strategus specification contains 1 unserved construct(s); inspect recipe_read_strategus()$unserved before execution.

Strict mode refuses the specification’s unserved inclusion statistics
before execution. Report mode is an explicit choice to run a documented
subset.

**Next:** [27. Scores and clinical
formulas](https://isglobal-brge.github.io/dsOMOPClient/articles/book-27-clinical.md).
