<div id="main" class="col-md-9" role="main">

# Disconnect an OMOP session

<div class="ref-description section level2">

Closes each server-side database handle, removes its temporary/staged
artifacts and then removes the public OMOP symbol. Every participating
node must report success and symbol removal is verified. On failure the
local session registry is retained so cleanup can be retried.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.disconnect(symbol = "omop", conns = NULL, datasources = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   symbol:

    Character; the session symbol to disconnect (default: "omop").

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

Invisible TRUE on success.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.connect`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
ds.omop.disconnect("omop")
} # }
```

</div>

</div>

</div>
