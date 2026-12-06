<div id="main" class="col-md-9" role="main">

# List available query templates (DEPRECATED)

<div class="ref-description section level2">

Deprecated shim for `ds.omop.analysis.list`. The curated query templates
are now part of the unified analysis catalog; this forwards to
`ds.omop.analysis.list()` and returns the catalog data frame.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.query.list(
  domain = NULL,
  provider = "native",
  symbol = "omop",
  conns = NULL,
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   domain:

    Character; optional domain filter. `NULL` (the default) returns all
    domains.

-   provider:

    Character; ignored (retained for back-compatibility).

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

Data frame of analysis-catalog entry metadata (the pooled view).

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.analysis.list`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
templates <- ds.omop.query.list()
head(templates)
} # }
```

</div>

</div>

</div>
