<div id="main" class="col-md-9" role="main">

# Row-bind two schema-identical server-side omop.table data frames

<div class="ref-description section level2">

Stacks two server-side, token-keyed data frames that share an identical
set of column names. The server re-gates the bound result on its
DISTINCT person count: because the gate counts distinct persons rather
than rows, binding a frame to itself cannot inflate the count and the
result is still blocked when it covers too few individuals.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.bind_rows(
  x = NULL,
  y,
  newobj = NULL,
  symbol = "omop",
  conns = NULL,
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    Character; name of the first (top) server-side `omop.table` symbol.
    If `NULL` (the default), the session's most recently produced output
    symbol is used.

-   y:

    Character; name of the second (bottom) server-side `omop.table`
    symbol (must have identical column names to `x` server-side).

-   newobj:

    Character; name of the server-side symbol to create. If `NULL`
    (default), a unique name is generated.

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

Invisibly, the name of the created server-side symbol (`newobj`).

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.merge`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
stacked <- ds.omop.bind_rows("wave1", "wave2")
} # }
```

</div>

</div>

</div>
