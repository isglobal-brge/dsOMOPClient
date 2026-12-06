<div id="main" class="col-md-9" role="main">

# Get column-level statistics

<div class="ref-description section level2">

Returns statistics for a single column in an OMOP CDM table: released
row, person and missing counts, the number of distinct values, and (for
numeric columns) the mean and standard deviation of one value per
person. All counts are disclosure-controlled on the server side. Like
`ds.mean`, the default view is per server.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.column.stats(
  table,
  column,
  concept_id = NULL,
  cohort = NULL,
  scope = c("per_site", "pooled"),
  pooling_policy = "strict",
  symbol = "omop",
  conns = NULL,
  execute = TRUE,
  type = "split",
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   table:

    Character; the CDM table name (e.g., `"condition_occurrence"`).

-   column:

    Character; the column name to profile (e.g.,
    `"condition_start_date"`, `"value_as_number"`).

-   concept_id:

    Integer or NULL; optional concept ID to restrict rows to a single
    concept of the table before computing the column statistics (e.g.,
    `value_as_number` for one measurement concept). Default: NULL for
    all rows. The server applies the same disclosure controls to the
    concept-filtered population.

-   cohort:

    Cohort reference (a `dsomop_cohort_handle`, a
    `cohort_definition_id`, or a server-side cohort table name), or
    NULL.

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

    Result view: `"split"` (default), `"both"`, or `"combine"`. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

A `dsomop_result`. Each `$per_site` entry is a list with `n_total`,
`n_missing`, `n_distinct` and, for person tables, `n_persons` (counts
released; a suppressed value is `NA`), plus `mean` and `sd` for numeric
columns. `$pooled` retains the fields for that column type, sums the
released counts, weights numeric means by contributing persons and pools
the SD. Unavailable statistics are typed `NA`. Cross-site overlap is
unknown: `n_distinct` is `NA`; `n_distinct_max` (maximum of site
cardinalities) is a lower bound and `n_distinct_sum` (their sum) an
upper bound on the union cardinality. Both bounds are `NA` if any site
cardinality is unavailable, under either pooling policy.
`n_distinct_basis` explains these bounds. `as.data.frame()` returns one
row per summary (with a server column for split results).

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
col_info <- ds.omop.column.stats("measurement", "value_as_number")
col_info$per_site$server1
} # }
```

</div>

</div>

</div>
