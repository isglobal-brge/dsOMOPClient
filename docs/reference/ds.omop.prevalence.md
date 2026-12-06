<div id="main" class="col-md-9" role="main">

# Covariate prevalence over a cohort, in one call

<div class="ref-description section level2">

Thin wrapper over `ds.omop.analysis.run` for the catalog's
feature-prevalence analysis (`"dsomop:fe.prevalence"`): the
per-covariate distinct-person count and proportion over a scoped cohort,
for one clinical domain. It builds the analysis params and delegates, so
cohort/table scoping, cross-server pooling, optional plotting, and the
ONE per-patient disclosure gate are inherited unchanged.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.prevalence(
  concept_id = NULL,
  cohort = NULL,
  domain = "condition",
  top_n = 50,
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

-   concept_id:

    Integer vector or `NULL`; when supplied, the gated result is
    narrowed to these covariate concept id(s) (a post-gate row subset).
    `NULL` (the default) returns the domain's top covariates.

-   cohort:

    Cohort reference to scope to: a `dsomop_cohort_handle`, a
    `cohort_definition_id`, or a server-side cohort table name. Required
    unless `tables` is given.

-   domain:

    Character; clinical domain by name (`"condition"`, `"drug"`,
    `"procedure"`, `"measurement"`, `"observation"`) or its code
    (`"0"`-`"4"`). Default `"condition"`.

-   top_n:

    Integer; number of top covariates to return (default 50).

-   tables:

    Optional character vector of `omop.table` symbol names to scope to
    (their distinct persons); may be combined with `cohort`.

-   plot:

    Logical; build the entry's client-side plot over the gated data
    (default `FALSE`). See `ds.omop.analysis.run`.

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

Because the cohort IS the analysis population, a `cohort` (or `tables`)
scope is required; an un-scoped call fails closed with a clear error
from the server rather than returning an empty frame.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.analysis.run`, `ds.omop.distribution`, `ds.omop.cohort.create`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
# Simplest path: top condition prevalence over a cohort, one call.
ds.omop.prevalence(cohort = my_cohort)

# A specific concept's prevalence (drug domain).
ds.omop.prevalence(concept_id = 1503297, cohort = my_cohort, domain = "drug")
} # }
```

</div>

</div>

</div>
