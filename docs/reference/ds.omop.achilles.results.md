<div id="main" class="col-md-9" role="main">

# Get Achilles count results

<div class="ref-description section level2">

Queries the `achilles_results` table on each connected server for the
specified analysis IDs. These are pre-computed count-based statistics
(e.g., person counts by gender, condition frequency). By default (as
`ds.table` does) the result has both views: counts are summed across
servers with suppression propagation, and a stratum suppressed or absent
on any server is left out of the pooled table.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.achilles.results(
  analysis_ids,
  scope = c("per_site", "pooled"),
  pooling_policy = "strict",
  symbol = "omop",
  conns = NULL,
  execute = TRUE,
  type = "both",
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   analysis_ids:

    Integer vector; the Achilles analysis IDs to retrieve (e.g.,
    `c(1, 2, 400)` for total persons, gender breakdown, and condition
    frequency).

-   scope:

    Deprecated alias of `type` (`"per_site"` or `"pooled"`).

-   pooling_policy:

    Character; `"strict"` (the default) leaves out a stratum absent on
    any server; `"pooled_only_ok"` sums the strata the servers returned.
    A stratum suppressed (NA) on any server is left out under both
    policies. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

-   symbol:

    Character; the session symbol used when the OMOP connection was
    initialised (default: `"omop"`).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   execute:

    Logical; if `FALSE`, returns a dry-run `dsomop_result` containing
    only the reproducible R code without contacting the servers.

-   type:

    Result view: `"both"` (default), `"split"`, or `"combine"`. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

A `dsomop_result` object. The `per_site` element contains per-server
data frames with columns `analysis_id`, `stratum_1` through `stratum_5`,
and `count_value`. The `pooled` element (if requested) contains the
aggregated data frame.

</div>

<div class="section level2">

## Details

Each analysis is a separate server request (dsOMOP 2.11.3 servers read
one analysis per request, so nested analyses are never released in one
result); the per-server frames are then stacked. A server is reported
unavailable when any of its requests fails.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
# Total person count (analysis 1) per server and pooled
res <- ds.omop.achilles.results(analysis_ids = 1)
res$pooled

# Gender breakdown per site only
gender <- ds.omop.achilles.results(analysis_ids = 2, type = "split")
gender$per_site
} # }
```

</div>

</div>

</div>
