<div id="main" class="col-md-9" role="main">

# Continuous-value distribution over a cohort, in one call

<div class="ref-description section level2">

Thin wrapper over `ds.omop.analysis.run` for the catalog's
continuous-covariate analysis (`"dsomop:fe.continuous"`): per-covariate
count and avg/sd/median/p10-p90 over a scoped cohort (measurement
values, age, or time-in-cohort). It builds the params and delegates,
inheriting scoping, pooling, optional plotting, and the ONE disclosure
gate (which strips min/max and masks sub-threshold stats) unchanged.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.distribution(
  cohort = NULL,
  metric = "measurement_value",
  domain = "measurement",
  top_n = 50,
  concept_id = NULL,
  tables = NULL,
  plot = FALSE,
  symbol = "omop",
  conns = NULL,
  type = "both",
  pooling_policy = "strict",
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   cohort:

    Cohort reference to scope to (handle, `cohort_definition_id`, or
    server-side table name). Required unless `tables` is given.

-   metric:

    Character; `"measurement_value"` (default), `"age"`, or
    `"time_in_cohort"`.

-   domain:

    Character; value domain for `metric = "measurement_value"` by name
    (`"measurement"` / `"observation"`) or code (`"3"`/`"4"`). Default
    `"measurement"`.

-   top_n:

    Integer; number of top covariates to return (default 50).

-   concept_id:

    Integer vector or `NULL`; narrow the gated result to these covariate
    concept id(s) (post-gate row subset). Default `NULL`.

-   tables:

    Optional character vector of `omop.table` symbol names to scope to;
    may be combined with `cohort`.

-   plot:

    Logical; build the entry's client-side plot (default `FALSE`).

-   symbol:

    Character; the session symbol (default `"omop"`).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   type:

    Result view: `"both"` (default), `"split"`, or `"combine"`;
    dsBaseClient-style aliases are accepted.

-   pooling_policy:

    Character; `"strict"` (default) or `"pooled_only_ok"`, passed to
    `ds.omop.analysis.run`.

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

A `dsomop_result` (see `ds.omop.analysis.run`).

</div>

<div class="section level2">

## Details

As with `ds.omop.prevalence`, the cohort IS the population, so a
`cohort`/`tables` scope is required; an un-scoped call errors clearly.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.analysis.run`, `ds.omop.prevalence`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
# Measurement-value distributions over a cohort, one call.
ds.omop.distribution(cohort = my_cohort)

# Age distribution of the cohort.
ds.omop.distribution(cohort = my_cohort, metric = "age")
} # }
```

</div>

</div>

</div>
