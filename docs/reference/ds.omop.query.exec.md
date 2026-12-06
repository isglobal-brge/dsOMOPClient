<div id="main" class="col-md-9" role="main">

# Execute a query template (DEPRECATED)

<div class="ref-description section level2">

Deprecated shim for `ds.omop.analysis.run`. Forwards to
`ds.omop.analysis.run()` using the entry's pack-prefixed catalog name.
For back-compatibility, `"aggregate"` mode returns a named list of
per-server data frames. The legacy caller-selected `"assign"` mode is
rejected: whether an analysis is an assign loader is server-owned
catalog metadata and must not be asserted by the client. Use
`ds.omop.analysis.run` directly for catalog-managed loaders. Disclosure
controls and cross-server pooling are handled by that path.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.query.exec(
  query_id,
  inputs = list(),
  mode = "aggregate",
  symbol = "omop",
  conns = NULL,
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   query_id:

    Character; the legacy query ID (e.g., `"condition_prevalence"`).

-   inputs:

    Named list; parameter values for the entry. Default: empty list.

-   mode:

    Character; only `"aggregate"` is accepted. The deprecated `"assign"`
    value now fails closed; assign behavior is selected from trusted
    server catalog metadata by `ds.omop.analysis.run`.

-   symbol:

    Character; the session symbol used when the OMOP connection was
    initialised (default: `"omop"`).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

A named list of per-server disclosure-controlled data frames. Use
`ds.omop.query.pool` to combine them, or prefer the pooled view returned
by `ds.omop.analysis.run` directly.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.analysis.run`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
results <- ds.omop.query.exec("condition_prevalence",
  inputs = list(concept_id = 201826))
pooled <- ds.omop.query.pool(results, query_id = "condition_prevalence")
} # }
```

</div>

</div>

</div>
