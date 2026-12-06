<div id="main" class="col-md-9" role="main">

# Get table-level statistics

<div class="ref-description section level2">

Returns row counts and person counts for the specified OMOP CDM table.
Results are disclosure-controlled on the server side (counts below the
minimum cell threshold are suppressed, surviving counts are released)
and returned per server and, by default, pooled (summed) across servers,
as `ds.dim` does.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.table.stats(
  table,
  stats = c("rows", "persons"),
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

-   table:

    Character; the CDM table name (e.g., `"condition_occurrence"`,
    `"person"`).

-   stats:

    Character vector; which statistics to compute: `"rows"` (total row
    count), `"persons"` (distinct person count) and `"date_range"`
    (first and last supported month). Default: `c("rows", "persons")`.

-   scope:

    Deprecated alias of `type`: `"per_site"` means `type = "split"`,
    `"pooled"` means `type = "both"`.

-   pooling_policy:

    Character; `"strict"` (default) or `"pooled_only_ok"`. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

-   symbol:

    Character; the session symbol (default: `"omop"`).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   execute:

    Logical; if `FALSE`, return a dry-run result containing only the
    generated call code (default: `TRUE`).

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

A `dsomop_result`. Each `$per_site` entry is a list with the released
`rows` and `persons` counts (a count the server suppressed is absent)
and, when requested, `date_range` (`column`, `min_month`, `max_month`).
`$pooled` has the same fields: counts summed over the servers and the
date range spanning them. A field released by only some sites remains
`NA` under strict pooling. Scalar summaries convert to one-row data
frames; nested date ranges are retained in list columns.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
result <- ds.omop.table.stats("condition_occurrence")
result$per_site$server1
result$pooled$persons

ds.omop.table.stats("drug_exposure", type = "split")
} # }
```

</div>

</div>

</div>
