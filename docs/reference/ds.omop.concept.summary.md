<div id="main" class="col-md-9" role="main">

# Summarise a value column scoped to one concept of one table

<div class="ref-description section level2">

Type-aware orchestrator that summarises a value column for a single
concept of a single OMOP CDM table. The unit of analysis is the
`(table, concept_id, column)` triple: in OMOP a value column only makes
sense within a concept (a `measurement` table mixes HbA1c, weight, blood
pressure, ...), so restricting to one concept yields an interpretable
distribution. Numeric and categorical value columns receive different
DataSHIELD-safe statistics:

-   A `*_concept_id` value column (e.g. `value_as_concept_id`) is
    treated as CATEGORICAL and summarised with `ds.omop.value.counts`
    (disclosure-safe frequency counts of the categories observed for
    this concept).

-   `value_as_number` (or any numeric value column) is treated as
    NUMERIC and summarised with both `ds.omop.column.stats` (n, mean,
    SD, missingness, distinct count) and `ds.omop.value.quantiles`
    (median, IQR, percentiles). Min/max are never returned: the server
    clamps quantile probabilities to \[0.05, 0.95\].

This function only adds a `concept_id` filter to queries that are
already disclosure-gated server-side; the existing gates fire on the
concept-filtered population, so a concept with too few persons is
blocked.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.concept.summary(
  table,
  concept_id,
  column = NULL,
  scope = c("per_site", "pooled"),
  pooling_policy = "strict",
  symbol = "omop",
  conns = NULL,
  type = "split",
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   table:

    Character; the CDM table name (e.g., `"measurement"`,
    `"observation"`).

-   concept_id:

    Integer; the OMOP concept ID to scope the value column(s) to (e.g.,
    the HbA1c measurement concept).

-   column:

    Character or NULL; a single value column to summarise. If NULL
    (default), the table's columns are fetched via `ds.omop.columns` and
    whichever of `c("value_as_number", "value_as_concept_id")` are
    present are summarised.

-   scope:

    Deprecated alias of `type` (`"per_site"` or `"pooled"`), passed
    through to the underlying calls.

-   pooling_policy:

    Character; `"strict"` (default) or `"pooled_only_ok"`, passed
    through to the underlying value-counts, column-stats and quantile
    calls. Value counts keep only values released by every server under
    both policies; `"pooled_only_ok"` lets the column statistics pool
    the servers that returned them. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

-   symbol:

    Character; the session symbol (default: `"omop"`).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   type:

    Result view propagated to every component: `"split"` (default) or
    `"both"`. The quantiles are never pooled.

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

A named `dsomop_summary` list with `table`, `concept_id`, `numeric`
(named-by-column list where each element is a list with `stats` and
`quantiles` `dsomop_result` objects, or NULL when no numeric value
column applies), and `categorical` (named-by-column list of
`dsomop_result` objects from value counts, or NULL when no categorical
value column applies). `as.data.frame()` returns one row with the nested
summaries in list columns and `NA` for an inapplicable component.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
# Distribution of value_as_number for an HbA1c measurement concept
summ <- ds.omop.concept.summary("measurement", concept_id = 3004410)
summ$numeric$value_as_number$stats$per_site$server1
summ$numeric$value_as_number$quantiles$per_site$server1

# Categorical value_as_concept_id breakdown for an observation concept
obs <- ds.omop.concept.summary("observation", concept_id = 4058243,
                                column = "value_as_concept_id")
obs$categorical$value_as_concept_id$per_site$server1
} # }
```

</div>

</div>

</div>
