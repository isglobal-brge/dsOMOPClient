<div id="main" class="col-md-9" role="main">

# Read and run the served parts of a Strategus specification

<div class="ref-description section level2">

Reads the JSON analysis specification used by Strategus 1.6 and produces
an inspectable execution plan. Cohort definitions pass through the
checked Circe bridge. Known modules map to existing dsOMOP analyses; no
upstream SQL, R code, serialized function, module loader or execution
settings are run.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_read_strategus(file_or_json, prefix = "strategus")

recipe_run_strategus(
  specification,
  unsupported = c("report", "error"),
  symbol = "omop",
  conns = NULL,
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   file_or_json:

    A local JSON path, JSON string or parsed plain list.

-   prefix:

    Prefix for generated population, output and server symbols.

-   specification:

    Input accepted by `recipe_read_strategus()`, or its result. A
    previously read specification is recompiled before execution.

-   unsupported:

    Whether to report unserved parts or stop before execution.

-   symbol:

    Server OMOP connection symbol.

-   conns, datasources:

    DataSHIELD connections, as in `recipe_execute()`.

</div>

<div class="section level2">

## Value

Read: an `omop_strategus_spec` with `recipes`, `jobs`, `coverage`,
`unserved`, source hash and upstream version. Run: an
`omop_strategus_result` with table symbols, protected `results`,
coverage and unserved records. Module-level source declarations are
retained locally for audit; they are not sent to servers.

</div>

<div class="section level2">

## Details

`recipe_read_strategus()` is local. Inspect `coverage` and `unserved`
before running. Every native analysis mapping is labelled `mapped`: its
dsOMOP estimand and protection contract apply. These are descriptive
adaptations, not a reproduction of all HADES results tables.
CohortGenerator definitions and protected cohort counts are supported.
Characterization target baselines map to the native descriptive Table 1;
custom FeatureExtraction selections are listed as unserved.
Time-to-event settings map to native day-offset histograms for simple
event outcomes. CohortIncidence designs map to native
first-target-episode, full-window descriptive incidence for simple
descendant-concept outcomes, zero clean windows and declared start/end
offsets. Native strata refer to the index episode; upstream
calendar-period denominator splitting is unserved.

Unsupported cohort clauses, non-neutral target restrictions, SQL-only
definitions, negative-control resources, cohort subsets, custom
covariate specifications, unsupported incidence settings and other
modules are retained in `unserved`. A refused cohort is never used as an
unfiltered scope. `unsupported = "error"` stops before any remote call
if this list is nonempty; `"report"` executes the served parts and
returns the list. Server publication and aggregate gates remain in
force. Results contain server table names and protected aggregate
results, never membership rows.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`recipe_load_phenotype`, `recipe_import_circe`, `ds.omop.analysis.run`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
study <- recipe_read_strategus("analysisSpecifications.json")
study$coverage
result <- recipe_run_strategus(study, datasources = conns)
} # }
```

</div>

</div>

</div>
