<div id="main" class="col-md-9" role="main">

# List available Achilles analyses

<div class="ref-description section level2">

Returns the catalog of Achilles analyses available on the connected
servers, optionally filtered by clinical domain. The catalog is defined
by the Achilles specification, so the pooled result is the catalog every
server returned identically; when the servers' catalogs differ, or a
server is unavailable, `$pooled` is `NULL` with `meta$pooling_reason`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.achilles.analyses(
  domain = NULL,
  symbol = "omop",
  conns = NULL,
  type = "both",
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   domain:

    Character; optional domain filter. Valid values include `"person"`,
    `"condition"`, `"drug"`, `"measurement"`, `"procedure"`,
    `"observation"`, `"visit"`, and `"device"`. `NULL` (the default)
    returns all domains.

-   symbol:

    Character; the session symbol used when the OMOP connection was
    initialised (default: `"omop"`).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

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

A `dsomop_result`. Each `$per_site` entry and the pooled consensus are
data frames listing analysis IDs, names, and associated domains.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
# All available analyses
catalog <- ds.omop.achilles.analyses()
catalog$pooled

# Only condition-related analyses
cond <- ds.omop.achilles.analyses(domain = "condition")
} # }
```

</div>

</div>

</div>
