<div id="main" class="col-md-9" role="main">

# 26. OHDSI results, quality checks and cohort exchange

<div class="learn-box">

**What you will learn**

Read reviewed OHDSI results, interpret protected data-quality checks,
exchange ATLAS cohorts and inspect which parts of a Strategus study can
run.

</div>

**You need:** the localhost Opal session with `omop.questionnaire_ohdsi`
and `conns` from [chapter
25](https://isglobal-brge.github.io/dsOMOPClient/articles/book-25-analyses.md).
For the local file examples, save the [visit
cohort](https://isglobal-brge.github.io/dsOMOPClient/articles/book-files/visit-cohort.json)
as `visit-cohort.json` and the [study
specification](https://isglobal-brge.github.io/dsOMOPClient/articles/book-files/study.json)
as `study.json` in your working directory. Both are small teaching
definitions, with no patient records.

<div class="section level2">

## Discover precomputed results

The unified catalogue can compute native analyses. The Achilles and
OHDSI readers below instead read reviewed **existing result tables**
attached to the resource. They do not launch the upstream tools.

<div id="cb1" class="sourceCode">

``` r
ds.omop.achilles.status(datasources = conns)
```

</div>

Availability identifies the tables the reader can see. It does not
certify their age, producer or study definition. `n_analyses` counts
reviewed definitions that these table types can serve, not analyses
populated in this database. The number of fired Heel warnings is
unavailable.

<div id="cb2" class="sourceCode">

``` r
ds.omop.achilles.results(analysis_ids = 1L, datasources = conns)
```

</div>

Analysis 1 is the precomputed person count, released with its count
protection. `ds.omop.achilles.catalog()` describes available result
analyses; `ds.omop.achilles.analyses()` lists registered definitions.
Precomputed readers have their own reviewed allowlist. A definition
available through `ds.omop.analysis.run()` need not be readable from an
arbitrary precomputed table. Distribution readers also mask unsupported
statistics; Heel’s local diagnostic text is controller-only.

<div id="cb3" class="sourceCode">

``` r
inventory <- ds.omop.ohdsi.tables(datasources = conns)
inventory$per_site[[1]][c("table_name", "tool_name", "schema_status")]
```

</div>

<div id="cb4" class="sourceCode">

``` r
counts <- ds.omop.ohdsi.results("cohort_count", datasources = conns)
counts
```

</div>

Read `cohort_subjects` as people and `cohort_entries` as entries. One
person can have several entries. The reader validates the complete
table’s identities and support before selecting released columns;
requesting fewer columns cannot remove a required support check. Keep
database and study identifiers when combining exports; [chapter
31](https://isglobal-brge.github.io/dsOMOPClient/articles/book-31-interoperability.md)
works through this.

</div>

<div class="section level2">

## Ask one data-quality question

DQD-style checks cover completeness, conformance and plausibility using
fixed check IDs and thresholds. Start with one question, rather than
requesting every check on a large database.

<div id="cb5" class="sourceCode">

``` r
quality <- ds.omop.dqd(check_id = "field_isrequired_person_gender_concept_id",
  conns = conns)
quality$per_site[[1]][c("check_id", "status", "violated", "denominator",
  "compliant", "percent", "decision")]
```

</div>

The teaching resource has 12 missing sex values among 48 people: the
released cells are 12 violating and 36 not violating, giving 25% and a
fail decision against the pinned 0% threshold. Every nonzero cell needs
enough distinct people. If either cell is small, the complete check has
no counts, percentage or decision. A clean table- or field-level check
reports zero violations and pass. Concept-level checks keep zero and
small violations indistinguishable.

The network view lists centres in pass, fail, suppressed and not-served
states. Its pooled violation share uses released cells only and names
contributing centres when partial. An institution may hide DQD with
`dsomop.dqd = FALSE`.

<div id="cb6" class="sourceCode">

``` r
ds.omop.dqd(check_id = "table_cdmtable_person", conns = conns)$per_site[[1]][
  c("check_id", "status", "violated", "decision")]
```

</div>

A structural pass says the table exists. It says nothing about its
patients. Other fixed statuses identify missing schema, unsupported
predicates or the absence of a person-support basis. These checks do not
return failing records and return a network view across sites. Checks
involving source values or true source concepts return
`not_served_source_field` without statistics from those fields.
`ds.omop.dqd()` uses the argument `conns`; the other readers in this
chapter accept `datasources`.

</div>

<div class="section level2">

## Check an ATLAS cohort before importing

ATLAS exports cohort expressions in Circe JSON. The teaching file
selects the first outpatient visit per person, ending on that visit’s
end date, with no prior-observation requirement. Check the actual file,
because support depends on its clauses, not just its event domain.

<div id="cb7" class="sourceCode">

``` r
check <- recipe_circe_check("visit-cohort.json", direction = "import")
check[c("supported", "issues")]
```

</div>

The checker is local. Supported clauses include staged first/last/all
selection, many nested inclusion groups, explicit observation
requirements, censoring and era collapse. Unknown or unrepresentable
clauses are refused with structural paths; source strings, unsupported
correlated criteria and unsupported custom eras are not silently
dropped.

<div id="cb8" class="sourceCode">

``` r
entry <- recipe_import_circe("visit-cohort.json", id = "visitors")
visitors <- omop_recipe(populations = list(entry),
  outputs = omop_output("members", rows = "visitors", format = "membership"))
recipe_explain(visitors, offline = TRUE)
```

</div>

The importer returns a population. We put it in a recipe and choose a
membership output. Importing does not read patients; execution creates a
private table.

<div id="cb9" class="sourceCode">

``` r
recipe_execute(visitors, out = c(members = "D_atlas_visitors"), datasources = conns)
dsBaseClient::ds.dim("D_atlas_visitors", datasources = conns)
```

</div>

There are 36 first-visit episodes in this resource. The remaining 12
people have no visit. Circe’s selection stages and collapse rules travel
with the imported population; replacing them with a superficially
similar native first-event definition can change eligibility.

<div id="cb10" class="sourceCode">

``` r
recipe_export_circe(visitors, population_id = "visitors", file = "reviewed-cohort.json")
recipe_circe_check("reviewed-cohort.json", direction = "import")$supported
```

</div>

The exported file passes the same import check. This checks the selected
`visitors` population. Checking a whole recipe with
`direction = "export"` also checks its other populations, including the
implicit `base` population, which need not have an exact Circe
representation.

Supported edits are translated back from the executable recipe. An
unsupported native edit refuses export instead of returning stale
original JSON. Concept sets can be exchanged separately with
`recipe_import_concept_sets()` and `recipe_export_concept_sets()`; keep
descendant, mapped and exclusion flags.

</div>

<div class="section level2">

## Reuse a PhenotypeLibrary definition

For this example, put the public definition
[10.json](https://isglobal-brge.github.io/dsOMOPClient/articles/book-files/phenotypes/10.json)
and its
[manifest](https://isglobal-brge.github.io/dsOMOPClient/articles/book-files/phenotypes/manifest.json)
in a local `phenotypes` directory. The [licence and source
note](https://isglobal-brge.github.io/dsOMOPClient/articles/book-files/phenotypes/README.md)
identify the snapshot. This definition concerns nausea or vomiting; it
is unrelated to the questionnaire’s first-visit example.

<div id="cb11" class="sourceCode">

``` r
phenotype <- recipe_load_phenotype(10L, source = "phenotypes")
recipe_explain(phenotype, offline = TRUE)
```

</div>

The manifest pins the source and hashes. The loader checks every
requested ID and translates its Circe clauses. SQL-only definitions and
unsupported clauses fail explicitly; a multi-ID load does not silently
omit a failed definition. If PhenotypeLibrary is installed locally,
`recipe_load_phenotype(10L)` reads its packaged definitions. A
successful load establishes a valid definition, not the presence of
eligible patients or clinical validity for your study.

</div>

<div class="section level2">

## Inspect a Strategus specification before execution

The teaching specification reuses the outpatient cohort and requests
cohort generation plus inclusion statistics.

<div id="cb12" class="sourceCode">

``` r
study <- recipe_read_strategus("study.json", prefix = "visits")
study$coverage[c("module", "status", "analysis")]
study$unserved[c("path", "reason")]
```

</div>

The supported cohort and count work is listed, together with the
unserved inclusion statistics. Other specifications can map selected
Characterization and incidence jobs to native analyses. Such a mapping
uses the declared native estimand; it does not promise all upstream
module behavior. Custom models, unsupported risk settings and other
unserved work stay visible.

<div id="cb13" class="sourceCode">

``` r
run <- recipe_run_strategus(study, unsupported = "report", datasources = conns)
run$results
```

</div>

We deliberately chose partial execution after inspecting the unserved
list. The result contains protected counts and server table handles,
never cohort rows. Retain `run$coverage` and `run$unserved` with the
study record.

</div>

<div class="section level2">

## Exercise: require complete coverage

How can you stop this specification before any server work if it
contains an unserved request?

Solution

<div id="cb14" class="sourceCode">

``` r
recipe_run_strategus(study, unsupported = "error", datasources = conns)
```

</div>

Strict mode refuses the specification’s unserved inclusion statistics
before execution. Report mode is an explicit choice to run a documented
subset.

**Next:** [27. Scores and clinical
formulas](https://isglobal-brge.github.io/dsOMOPClient/articles/book-27-clinical.md).

</div>

</div>
